;;;; CL2.2a searchable-dropdown and tag-input models.

(cl:in-package #:eikonal.clim.tests)

(def-suite* :eikonal.clim.searchable-input
  :in :eikonal.clim)

(defclass async-test-source (candidate-source)
  ((query :initform nil :accessor async-test-source-query)
   (on-results :initform nil :accessor async-test-source-on-results)
   (on-error :initform nil :accessor async-test-source-on-error)
   (cancel-count :initform 0 :accessor async-test-source-cancel-count)))

(defmethod candidate-source-start-search
    ((source async-test-source) query &key limit on-results on-error)
  (declare (ignore limit))
  (setf (async-test-source-query source) query
        (async-test-source-on-results source) on-results
        (async-test-source-on-error source) on-error)
  :async-request)

(defmethod candidate-source-cancel-search ((source async-test-source) token)
  (declare (ignore token))
  (incf (async-test-source-cancel-count source)))

(test candidate.protocol
  "Strings, candidate objects, and arbitrary values implement the protocol."
  (let ((candidate (make-instance 'candidate
                                  :label "Alpha" :value 1 :disabled-p t)))
    (is (equal "Alpha" (candidate-label candidate)))
    (is (= 1 (candidate-value candidate)))
    (is (candidate-disabled-p candidate)))
  (is (equal "x" (candidate-label "x")))
  (is (equal "x" (candidate-value "x")))
  (is (null (candidate-disabled-p "x")))
  (is (equal "42" (candidate-label 42)))
  (is (= 42 (candidate-value 42))))

(test candidate-source.filter-and-limit
  "Default filtering is case-insensitive substring and honours the limit."
  (let ((source (make-instance 'candidate-source
                               :items (list "alpha" "beta" "gamma" "delta")
                               :limit 2)))
    (is (equal '("alpha" "beta") (candidate-source-search source "a")))
    (is (equal '("alpha") (candidate-source-search source "alp")))
    (is (null (candidate-source-search source "zzz")))
    (is (equal '("gamma") (candidate-source-search source "GAM")))
    (is (equal '("alpha" "beta" "gamma" "delta")
               (candidate-source-search source "" :limit 10)))))

(test candidate-source.custom-filter-and-function
  "Custom filters and search functions override the default scan."
  (let ((source
          (make-instance 'candidate-source
                         :items (list "a" "bb" "ccc")
                         :filter (lambda (candidate query)
                                   (declare (ignore query))
                                   (> (length (candidate-label candidate)) 1)))))
    (is (equal '("bb" "ccc") (candidate-source-search source ""))))
  (let ((source
          (make-instance 'candidate-source
                         :search-function
                         (lambda (query limit)
                           (declare (ignore query limit))
                           (list "x")))))
    (is (equal '("x") (candidate-source-search source "q")))))

(test candidate-source.sync-and-error
  "START-SEARCH delivers sync results and routes errors to ON-ERROR."
  (let* ((source (make-instance 'candidate-source
                                :items (list "alpha" "beta")))
         (results nil)
         (condition nil))
    (candidate-source-start-search
     source "a"
     :on-results (lambda (value) (setf results value))
     :on-error (lambda (error) (setf condition error)))
    (is (equal '("alpha" "beta") results))
    (is (null condition)))
  (let* ((source
           (make-instance 'candidate-source
                          :search-function
                          (lambda (query limit)
                            (declare (ignore query limit))
                            (error "search failed"))))
         (condition nil))
    (candidate-source-start-search
     source "q"
     :on-results (lambda (value) (declare (ignore value)))
     :on-error (lambda (error) (setf condition error)))
    (is (typep condition 'error))))

(test searchable-input.open-filter-select-accept
  "Opening searches, typing filters, and accepting commits the selection."
  (let* ((source (make-instance 'candidate-source
                                :items (list "alpha" "beta" "gamma")))
         (state (make-instance 'searchable-input :source source)))
    (is (eq :closed (searchable-input-status state)))
    (searchable-input-open state)
    (is (searchable-input-open-p state))
    (is (eq :ready (searchable-input-status state)))
    (is (= 0 (searchable-input-selected-index state)))
    (searchable-input-set-query state "ga")
    (is (equal '("gamma") (searchable-input-candidates state)))
    (is (= 0 (searchable-input-selected-index state)))
    (is (equal "gamma" (searchable-input-accept state)))
    (is (equal "gamma" (searchable-input-value state)))
    (is (equal "gamma" (searchable-input-value-label state)))
    (is (null (searchable-input-open-p state)))))

(test searchable-input.disabled-candidates
  "Navigation skips disabled candidates and stops at the ends."
  (let* ((first (make-instance 'candidate :label "a" :value 1 :disabled-p t))
         (second (make-instance 'candidate :label "b" :value 2))
         (third (make-instance 'candidate :label "c" :value 3 :disabled-p t))
         (fourth (make-instance 'candidate :label "d" :value 4))
         (source (make-instance 'candidate-source
                                :items (list first second third fourth)))
         (state (make-instance 'searchable-input :source source)))
    (searchable-input-open state)
    (is (= 1 (searchable-input-selected-index state)))
    (is (eq fourth (searchable-input-select-next state)))
    (is (= 3 (searchable-input-selected-index state)))
    (is (null (searchable-input-select-next state)))
    (is (eq second (searchable-input-select-previous state)))
    (is (= 1 (searchable-input-selected-index state)))
    (is (null (searchable-input-select-previous state)))
    (is (eq fourth (searchable-input-select-candidate state fourth)))
    (is (= 3 (searchable-input-selected-index state)))))

(test searchable-input.custom-value
  "A custom value is accepted only when allowed."
  (let* ((source (make-instance 'candidate-source :items nil))
         (state (make-instance 'searchable-input :source source)))
    (searchable-input-open state)
    (searchable-input-set-query state "my value")
    (is (eq :empty (searchable-input-status state)))
    (is (equal "my value" (searchable-input-accept state))))
  (let* ((source (make-instance 'candidate-source :items nil))
         (state (make-instance 'searchable-input
                               :source source
                               :allow-custom-value-p nil)))
    (searchable-input-open state)
    (searchable-input-set-query state "my value")
    (is (null (searchable-input-accept state)))
    (is (null (searchable-input-value state)))))

(test searchable-input.close-restores-query
  "Closing without accepting restores the query to the committed label."
  (let ((state (make-instance 'searchable-input
                              :value "saved"
                              :value-label "saved")))
    (searchable-input-open state)
    (searchable-input-set-query state "typed")
    (is (equal "typed" (searchable-input-query state)))
    (searchable-input-close state)
    (is (equal "saved" (searchable-input-query state)))
    (is (equal "saved" (searchable-input-value-label state)))))

(test searchable-input.status-and-errors
  "Status separates closed/empty/loading/validation and disabled states."
  (let* ((source (make-instance 'candidate-source :items nil))
         (state (make-instance 'searchable-input :source source)))
    (is (eq :closed (searchable-input-status state)))
    (searchable-input-open state)
    (is (eq :empty (searchable-input-status state)))
    (searchable-input-set-error state "bad value")
    (is (eq :error (searchable-input-status state)))
    (searchable-input-refresh state)
    (is (eq :error (searchable-input-status state)))
    (searchable-input-clear state)
    (is (eq :empty (searchable-input-status state)))
    (searchable-input-close state)
    (is (eq :closed (searchable-input-status state))))
  (let* ((source (make-instance 'candidate-source :items nil))
         (state (make-instance 'searchable-input
                               :source source
                               :disabled-p t)))
    (is (eq :disabled (searchable-input-status state)))
    (is (null (searchable-input-open state)))
    (is (null (searchable-input-set-query state "x")))
    (is (null (searchable-input-clear state)))))

(test searchable-input.search-error
  "A provider error is exposed through SEARCH-ERROR instead of signalling."
  (let* ((source
           (make-instance 'candidate-source
                          :search-function
                          (lambda (query limit)
                            (declare (ignore query limit))
                            (error "provider failed"))))
         (state (make-instance 'searchable-input :source source)))
    (searchable-input-open state)
    (is (typep (searchable-input-search-error state) 'error))
    (is (eq :error (searchable-input-status state)))
    (is (null (searchable-input-loading-p state)))))

(test searchable-input.async-generation
  "Async results update only the current generation; close cancels."
  (let* ((source (make-instance 'async-test-source))
         (updates 0)
         (state (make-instance 'searchable-input
                               :source source
                               :on-update (lambda (state)
                                            (declare (ignore state))
                                            (incf updates)))))
    (searchable-input-open state)
    (is (searchable-input-loading-p state))
    (is (eq :loading (searchable-input-status state)))
    (is (equal "" (async-test-source-query source)))
    (let ((first-results (async-test-source-on-results source)))
      (searchable-input-set-query state "be")
      (is (= 1 (async-test-source-cancel-count source)))
      (funcall first-results (list "stale"))
      (is (null (searchable-input-candidates state)))
      (is (searchable-input-loading-p state))
      (is (= 0 updates))
      (let ((second-results (async-test-source-on-results source)))
        (funcall second-results (list "beta" "berry"))
        (is (equal '("beta" "berry") (searchable-input-candidates state)))
        (is (null (searchable-input-loading-p state)))
        (is (= 0 (searchable-input-selected-index state)))
        (is (= 1 updates)))
      (searchable-input-close state)
      (is (= 2 (async-test-source-cancel-count source))))))

(test tag-input.add-remove-errors
  "Tags are trimmed, duplicates and validator errors are reported."
  (let* ((seen nil)
         (state
           (make-instance
            'tag-input
            :on-change (lambda (values) (push (copy-list values) seen))
            :validator (lambda (tag)
                         (values (not (string= tag "bad"))
                                 "cannot be bad")))))
    (is (equal "a" (tag-input-add state " a ")))
    (is (equal '("a") (tag-input-values state)))
    (is (null (tag-input-add state "a")))
    (is (equal "duplicate tag" (tag-input-error state)))
    (is (null (tag-input-add state "bad")))
    (is (equal "cannot be bad" (tag-input-error state)))
    (is (equal "b" (tag-input-add state "b")))
    (is (null (tag-input-error state)))
    (is (equal '("a" "b") (tag-input-values state)))
    (is (equal '("b") (tag-input-remove state "a")))
    (is (not (null seen)))))

(test tag-input.commit
  "Commit splits on separators, keeps failed parts, and reports one error."
  (let ((state
          (make-instance
           'tag-input
           :separators (list #\, #\;)
           :validator (lambda (tag)
                        (values (not (string= tag "bad"))
                                "invalid tag")))))
    (tag-input-set-query state "a, b;bad,c,")
    (is (equal '("a" "b" "c") (tag-input-commit state)))
    (is (equal '("a" "b" "c") (tag-input-values state)))
    (is (equal "bad" (tag-input-query state)))
    (is (equal "invalid tag" (tag-input-error state)))
    (tag-input-set-query state "bad,ok")
    (is (equal '("ok") (tag-input-commit state)))
    (is (equal '("a" "b" "c" "ok") (tag-input-values state)))
    (is (equal "bad" (tag-input-query state)))
    (is (equal "invalid tag" (tag-input-error state)))))

(test tag-input.clear-and-disabled
  "Clear removes tags/query/error; disabled inputs are inert."
  (let ((state (make-instance 'tag-input
                              :values (list "a" "b")
                              :query "x"
                              :error "old")))
    (tag-input-clear state)
    (is (null (tag-input-values state)))
    (is (equal "" (tag-input-query state)))
    (is (null (tag-input-error state))))
  (let ((state (make-instance 'tag-input
                              :disabled-p t
                              :values (list "a"))))
    (is (null (tag-input-add state "b")))
    (is (null (tag-input-remove state "a")))
    (is (null (tag-input-set-query state "x")))
    (is (null (tag-input-commit state)))
    (is (null (tag-input-clear state)))
    (is (equal '("a") (tag-input-values state)))))

(test tag-input.on-change
  "On-change fires for add/remove/clear and once per commit batch."
  (let* ((count 0)
         (last nil)
         (state (make-instance
                 'tag-input
                 :on-change (lambda (values)
                              (incf count)
                              (setf last values)))))
    (tag-input-add state "a")
    (is (= 1 count))
    (tag-input-set-query state "b,c")
    (tag-input-commit state)
    (is (= 2 count))
    (is (equal '("a" "b" "c") last))
    (tag-input-remove state "b")
    (is (= 3 count))
    (tag-input-clear state)
    (is (= 4 count))))
