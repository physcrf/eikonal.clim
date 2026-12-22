;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;; CL2.2a: searchable-dropdown and tag/chip input models.
;;;
;;; This is deliberately the document/theme-independent model layer.  It owns
;;; candidate filtering, selection/accept semantics, async request generations,
;;; validation errors, and tag parsing.  A future pane maps keyboard and pointer
;;; events onto these operations; nothing here touches a frame or a document.
;;;
;;; Keyboard contract for the future pane:
;;;   searchable input: typing opens/updates the query; Up/Down move the
;;;   selection; Enter accepts the selected candidate (or the typed custom value);
;;;   Escape closes and restores the current value label.
;;;   tag input: a separator or Enter commits the query; Backspace on an empty
;;;   query removes the last tag; a chip's remove action calls TAG-INPUT-REMOVE.

(in-package #:eikonal.clim.internals)

;;; ---------------------------------------------------------------------------
;;; Candidates
;;; ---------------------------------------------------------------------------

(defclass candidate ()
  ((label :initarg :label :initform "" :reader candidate-label)
   (value :initarg :value :initform nil :reader candidate-value)
   (disabled-p :initarg :disabled-p :initform nil :reader candidate-disabled-p))
  (:documentation
   "A candidate with a display label, an arbitrary value, and a disabled flag.
The default protocol also accepts strings and arbitrary objects."))

(defmethod candidate-label ((candidate string)) candidate)
(defmethod candidate-value ((candidate string)) candidate)
(defmethod candidate-disabled-p ((candidate string)) nil)

(defmethod candidate-label ((candidate t)) (princ-to-string candidate))
(defmethod candidate-value ((candidate t)) candidate)
(defmethod candidate-disabled-p ((candidate t)) nil)

(defclass candidate-source ()
  ((items :initarg :items :initform nil :accessor candidate-source-items)
   (filter :initarg :filter :initform nil :accessor candidate-source-filter)
   (limit :initarg :limit :initform nil :accessor candidate-source-limit)
   (async-p :initarg :async-p :initform nil :accessor candidate-source-async-p)
   (search-function :initarg :search-function :initform nil
                    :accessor candidate-source-search-function))
  (:documentation
   "A candidate provider.  ITEMS may be a list or a zero-argument function.
FILTER is a function of (CANDIDATE QUERY); SEARCH-FUNCTION, if present, takes
(QUERY LIMIT) and overrides local filtering.  ASYNC-P is informational: an async
provider specializes CANDIDATE-SOURCE-START-SEARCH and
CANDIDATE-SOURCE-CANCEL-SEARCH."))

(defun %candidate-source-filter (candidate query)
  (let ((query (if query (string query) ""))
        (label (candidate-label candidate)))
    (or (zerop (length query))
        (not (null (search (string-downcase query)
                           (string-downcase label)))))))

(defgeneric candidate-source-search (source query &key limit)
  (:documentation
   "Return candidates matching QUERY, bounded by LIMIT when positive."))

(defmethod candidate-source-search ((source candidate-source) query
                                    &key limit)
  (let* ((query (if query (string query) ""))
         (effective-limit (or limit (candidate-source-limit source)))
         (search-function (candidate-source-search-function source)))
    (if search-function
        (funcall search-function query effective-limit)
        (let* ((items (candidate-source-items source))
               (items (if (functionp items) (funcall items) items))
               (filter (or (candidate-source-filter source)
                           #'%candidate-source-filter))
               (matches
                 (remove-if-not
                  (lambda (candidate)
                    (funcall filter candidate query))
                  items)))
          (if (and effective-limit (plusp effective-limit))
              (subseq matches 0
                      (min effective-limit (length matches)))
              matches)))))

(defgeneric candidate-source-start-search
    (source query &key limit on-results on-error)
  (:documentation
   "Start a search and arrange ON-RESULTS (or ON-ERROR).  Returns an opaque
request token that CANDIDATE-SOURCE-CANCEL-SEARCH can cancel."))

(defmethod candidate-source-start-search
    ((source candidate-source) query
     &key limit on-results on-error)
  (handler-case
      (let ((results (candidate-source-search source query :limit limit)))
        (when on-results (funcall on-results results))
        nil)
    (error (condition)
      (if on-error
          (funcall on-error condition)
          (error condition)))))

(defgeneric candidate-source-cancel-search (source token)
  (:documentation "Cancel a request token returned by START-SEARCH."))

(defmethod candidate-source-cancel-search ((source candidate-source) token)
  (declare (ignore source token))
  nil)

;;; ---------------------------------------------------------------------------
;;; Searchable input model
;;; ---------------------------------------------------------------------------

(defclass searchable-input ()
  ((source :initarg :source :initform nil
           :accessor searchable-input-source)
   (query :initarg :query :initform "" :accessor searchable-input-query)
   (candidates :initform nil :accessor searchable-input-candidates)
   (selected-index :initform nil :accessor searchable-input-selected-index)
   (value :initarg :value :initform nil :accessor searchable-input-value)
   (value-label :initarg :value-label :initform ""
                :accessor searchable-input-value-label)
   (open-p :initform nil :accessor searchable-input-open-p)
   (loading-p :initform nil :accessor searchable-input-loading-p)
   ;; Caller-owned validation error and provider/search error are separate.
   (error :initarg :error :initform nil :accessor searchable-input-error)
   (search-error :initform nil :accessor searchable-input-search-error)
   (disabled-p :initarg :disabled-p :initform nil
               :accessor searchable-input-disabled-p)
   (allow-custom-value-p :initarg :allow-custom-value-p :initform t
                         :accessor searchable-input-allow-custom-value-p)
   (auto-select-first-p :initarg :auto-select-first-p :initform t
                        :accessor searchable-input-auto-select-first-p)
   (limit :initarg :limit :initform nil :accessor searchable-input-limit)
   (on-update :initarg :on-update :initform nil
              :accessor searchable-input-on-update)
   (generation :initform 0 :accessor searchable-input-generation)
   (request :initform nil :accessor searchable-input-request))
  (:documentation
   "State for an embeddable searchable dropdown.

The current selection is an index into CANDIDATES; VALUE/VALUE-LABEL are the
committed pair and QUERY is the editable text.  Disabled inputs are inert for
open/query/accept/clear.  A separate validation ERROR can be set by the caller
and survives a search refresh."))

(defun %searchable-input-first-enabled-index (candidates)
  (position-if-not #'candidate-disabled-p candidates))

(defun %searchable-input-cancel-request (state)
  (let ((request (searchable-input-request state))
        (source (searchable-input-source state)))
    (when request
      (candidate-source-cancel-search source request))
    (setf (searchable-input-request state) nil)))

(defun %searchable-input-notify (state)
  (let ((callback (searchable-input-on-update state)))
    (when callback
      (funcall callback state))))

(defun searchable-input-refresh (state)
  "Start a new search for the current query; stale callbacks are ignored."
  (let ((source (searchable-input-source state)))
    (if (or (searchable-input-disabled-p state) (null source))
        (progn
          (incf (searchable-input-generation state))
          (%searchable-input-cancel-request state)
          (setf (searchable-input-candidates state) nil
                (searchable-input-selected-index state) nil
                (searchable-input-loading-p state) nil
                (searchable-input-search-error state) nil)
          nil)
        (let* ((generation (incf (searchable-input-generation state)))
               (query (searchable-input-query state)))
          (%searchable-input-cancel-request state)
          (setf (searchable-input-loading-p state) t
                (searchable-input-selected-index state) nil
                (searchable-input-search-error state) nil)
          (handler-case
              (setf (searchable-input-request state)
                    (candidate-source-start-search
                     source query
                     :limit (searchable-input-limit state)
                     :on-results
                     (lambda (results)
                       (when (= generation
                                (searchable-input-generation state))
                         (let ((results (coerce results 'list)))
                           (setf
                            (searchable-input-candidates state) results
                            (searchable-input-selected-index state)
                            (and (searchable-input-auto-select-first-p state)
                                 (%searchable-input-first-enabled-index results))
                            (searchable-input-loading-p state) nil))
                         (%searchable-input-notify state)))
                     :on-error
                     (lambda (condition)
                       (when (= generation
                                (searchable-input-generation state))
                         (setf
                          (searchable-input-search-error state) condition
                          (searchable-input-candidates state) nil
                          (searchable-input-selected-index state) nil
                          (searchable-input-loading-p state) nil)
                         (%searchable-input-notify state)))))
            (error (condition)
              (when (= generation (searchable-input-generation state))
                (setf (searchable-input-search-error state) condition
                      (searchable-input-loading-p state) nil)
                (%searchable-input-notify state))))
          t))))

(defun searchable-input-open (state &key query)
  "Open STATE, optionally replacing the query, and start searching."
  (when (searchable-input-disabled-p state)
    (return-from searchable-input-open nil))
  (when query
    (setf (searchable-input-query state) (string query)))
  (setf (searchable-input-open-p state) t)
  (searchable-input-refresh state)
  state)

(defun searchable-input-set-query (state query &key open)
  "Replace the editable query; search if already open or :OPEN is true."
  (when (searchable-input-disabled-p state)
    (return-from searchable-input-set-query nil))
  (setf (searchable-input-query state) (if query (string query) ""))
  (when open
    (setf (searchable-input-open-p state) t))
  (when (searchable-input-open-p state)
    (searchable-input-refresh state))
  state)

(defun searchable-input-close (state &key (restore t))
  "Close STATE without committing; by default restore the query to the label."
  (incf (searchable-input-generation state))
  (%searchable-input-cancel-request state)
  (setf (searchable-input-open-p state) nil
        (searchable-input-loading-p state) nil
        (searchable-input-search-error state) nil
        (searchable-input-candidates state) nil
        (searchable-input-selected-index state) nil)
  (when restore
    (setf (searchable-input-query state)
          (searchable-input-value-label state)))
  state)

(defun %searchable-input-move (state direction)
  (let* ((candidates (searchable-input-candidates state))
         (count (length candidates))
         (current (searchable-input-selected-index state)))
    (when (plusp count)
      (if (eq direction :next)
          (loop for index from (if current (1+ current) 0) below count
                for candidate = (nth index candidates)
                unless (candidate-disabled-p candidate)
                  do (setf (searchable-input-selected-index state) index)
                     (return candidate))
          (loop for index from (if current (1- current) (1- count)) downto 0
                for candidate = (nth index candidates)
                unless (candidate-disabled-p candidate)
                  do (setf (searchable-input-selected-index state) index)
                     (return candidate))))))

(defun searchable-input-select-next (state)
  (unless (searchable-input-disabled-p state)
    (%searchable-input-move state :next)))

(defun searchable-input-select-previous (state)
  (unless (searchable-input-disabled-p state)
    (%searchable-input-move state :previous)))

(defun searchable-input-select-candidate (state candidate)
  "Select CANDIDATE (by EQUAL) and return it, or NIL when not present."
  (unless (searchable-input-disabled-p state)
    (let ((index (position candidate
                           (searchable-input-candidates state)
                           :test #'equal)))
      (when index
        (setf (searchable-input-selected-index state) index)
        candidate))))

(defun searchable-input-accept (state)
  "Commit the selected candidate or the typed custom value, then close."
  (when (searchable-input-disabled-p state)
    (return-from searchable-input-accept nil))
  (let* ((candidates (searchable-input-candidates state))
         (index (searchable-input-selected-index state))
         (candidate (and index (nth index candidates)))
         (candidate (and candidate
                         (not (candidate-disabled-p candidate))
                         candidate)))
    (cond
      (candidate
       (let ((label (candidate-label candidate)))
         (setf (searchable-input-value state) (candidate-value candidate)
               (searchable-input-value-label state) label
               (searchable-input-query state) label
               (searchable-input-error state) nil)
         (searchable-input-close state :restore nil)
         (candidate-value candidate)))
      ((and (searchable-input-allow-custom-value-p state)
            (plusp (length (searchable-input-query state))))
       (let ((query (searchable-input-query state)))
         (setf (searchable-input-value state) query
               (searchable-input-value-label state) query
               (searchable-input-error state) nil)
         (searchable-input-close state :restore nil)
         query))
      (t nil))))

(defun searchable-input-clear (state)
  "Clear the committed value and query; refresh if the dropdown is open."
  (when (searchable-input-disabled-p state)
    (return-from searchable-input-clear nil))
  (incf (searchable-input-generation state))
  (%searchable-input-cancel-request state)
  (setf (searchable-input-value state) nil
        (searchable-input-value-label state) ""
        (searchable-input-query state) ""
        (searchable-input-error state) nil
        (searchable-input-search-error state) nil
        (searchable-input-candidates state) nil
        (searchable-input-selected-index state) nil
        (searchable-input-loading-p state) nil)
  (when (searchable-input-open-p state)
    (searchable-input-refresh state))
  state)

(defun searchable-input-set-value (state value &key label)
  "Set the committed value/label and close the dropdown."
  (when (searchable-input-disabled-p state)
    (return-from searchable-input-set-value nil))
  (let ((label (if label
                   label
                   (if value (candidate-label value) ""))))
    (setf (searchable-input-value state) value
          (searchable-input-value-label state) label
          (searchable-input-query state) label
          (searchable-input-error state) nil)
    (searchable-input-close state :restore nil)
    state))

(defun searchable-input-set-error (state error)
  "Set or clear the caller-owned validation error."
  (setf (searchable-input-error state) error)
  state)

(defun searchable-input-status (state)
  "One of :DISABLED, :CLOSED, :LOADING, :ERROR, :EMPTY, :READY."
  (cond
    ((searchable-input-disabled-p state) :disabled)
    ((not (searchable-input-open-p state)) :closed)
    ((searchable-input-error state) :error)
    ((searchable-input-loading-p state) :loading)
    ((searchable-input-search-error state) :error)
    ((null (searchable-input-candidates state)) :empty)
    (t :ready)))

;;; ---------------------------------------------------------------------------
;;; Tag / chip input model
;;; ---------------------------------------------------------------------------

(defparameter +tag-input-whitespace+ '(#\Space #\Tab #\Newline #\Return))

(defclass tag-input ()
  ((values :initarg :values :initform nil :accessor tag-input-values)
   (query :initarg :query :initform "" :accessor tag-input-query)
   (separators :initarg :separators :initform (list #\,)
               :accessor tag-input-separators)
   (allow-duplicates-p :initarg :allow-duplicates-p :initform nil
                       :accessor tag-input-allow-duplicates-p)
   (validator :initarg :validator :initform nil
              :accessor tag-input-validator)
   (error :initarg :error :initform nil :accessor tag-input-error)
   (disabled-p :initarg :disabled-p :initform nil
               :accessor tag-input-disabled-p)
   (on-change :initarg :on-change :initform nil
              :accessor tag-input-on-change))
  (:documentation
   "Committed tags plus the editable query.  Tags are trimmed strings.
VALIDATOR is called with a tag and returns (values OK MESSAGE); MESSAGE is used
as the error when OK is false."))

(defun %tag-input-normalize (value)
  (string-trim +tag-input-whitespace+
               (if (stringp value) value (princ-to-string value))))

(defun %tag-input-split (query separators)
  (let ((query (if query query ""))
        (parts nil)
        (start 0))
    (loop for index from 0 below (length query)
          when (member (char query index) separators)
            do (push (subseq query start index) parts)
               (setf start (1+ index)))
    (push (subseq query start) parts)
    (loop for part in (nreverse parts)
          for trimmed = (%tag-input-normalize part)
          unless (string= trimmed "")
            collect trimmed)))

(defun %tag-input-add-one (state value)
  "Validate VALUE without mutating STATE.  Returns (values TAG ERROR)."
  (let ((tag (%tag-input-normalize value)))
    (cond
      ((string= tag "") (values nil nil))
      ((and (not (tag-input-allow-duplicates-p state))
            (member tag (tag-input-values state) :test #'string=))
       (values nil "duplicate tag"))
      (t
       (let ((validator (tag-input-validator state)))
         (if validator
             (multiple-value-bind (ok message)
                 (funcall validator tag)
               (if ok
                   (values tag nil)
                   (values nil (or message "invalid tag"))))
             (values tag nil)))))))

(defun %tag-input-notify (state)
  (let ((callback (tag-input-on-change state)))
    (when callback
      (funcall callback (tag-input-values state)))))

(defun tag-input-add (state value)
  "Add one tag, returning it or NIL; invalid/duplicate tags set TAG-INPUT-ERROR."
  (when (tag-input-disabled-p state)
    (return-from tag-input-add nil))
  (multiple-value-bind (tag message)
      (%tag-input-add-one state value)
    (cond
      (tag
       (setf (tag-input-values state)
             (append (tag-input-values state) (list tag))
             (tag-input-error state) nil)
       (%tag-input-notify state)
       tag)
      (message
       (setf (tag-input-error state) message)
       nil)
      (t nil))))

(defun tag-input-remove (state value)
  "Remove every tag equal to VALUE; returns the remaining values."
  (when (tag-input-disabled-p state)
    (return-from tag-input-remove nil))
  (let ((tag (%tag-input-normalize value)))
    (setf (tag-input-values state)
          (remove tag (tag-input-values state) :test #'string=)
          (tag-input-error state) nil)
    (%tag-input-notify state)
    (tag-input-values state)))

(defun tag-input-set-query (state query)
  "Replace the editable query and clear the previous error."
  (when (tag-input-disabled-p state)
    (return-from tag-input-set-query nil))
  (setf (tag-input-query state) (if query (string query) "")
        (tag-input-error state) nil)
  state)

(defun %tag-input-join (parts separator)
  (if (null parts)
      ""
      (with-output-to-string (out)
        (loop for part in parts
              for first = t then nil
              do (unless first (write-char separator out))
                 (write-string part out)))))

(defun tag-input-commit (state)
  "Split the query on separators, add valid tags, and keep failed parts.

Returns the added tags.  Valid tags are appended even when another part fails;
failed parts remain in the query and TAG-INPUT-ERROR describes the first failure."
  (when (tag-input-disabled-p state)
    (return-from tag-input-commit nil))
  (let* ((parts (%tag-input-split (tag-input-query state)
                                  (tag-input-separators state)))
         (added nil)
         (failed nil)
         (first-error nil))
    (dolist (part parts)
      (multiple-value-bind (tag message)
          (%tag-input-add-one state part)
        (cond
          (tag
           (push tag added)
           (setf (tag-input-values state)
                 (append (tag-input-values state) (list tag))))
          (message
           (push part failed)
           (unless first-error (setf first-error message))))))
    (setf (tag-input-query state)
          (if failed
              (%tag-input-join (nreverse failed)
                               (or (first (tag-input-separators state)) #\,))
              "")
          (tag-input-error state) first-error)
    (when added
      (setf added (nreverse added))
      (%tag-input-notify state))
    added))

(defun tag-input-clear (state)
  "Remove all tags and the query, and clear the error."
  (when (tag-input-disabled-p state)
    (return-from tag-input-clear nil))
  (setf (tag-input-values state) nil
        (tag-input-query state) ""
        (tag-input-error state) nil)
  (%tag-input-notify state)
  state)
