;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;;  (c) copyright 2026 Daniel Kochmański <daniel@turtleware.eu>
;;;
;;; ---------------------------------------------------------------------------
;;;
;;; Clipboard support. SDL2 stores the text in the clipboard of the window
;;; system, so this backend implements the "store/load" flavour of the
;;; selection protocol, while backends which communicate with the X11 protocol
;;; directly (i.e CLX) implement the "producer/consumer" flavour. That means
;;; that here the data lives in the clipboard and not in the image:
;;;
;;; - the boxes :CLIPBOARD and :PRIMARY are backed by the clipboard of the
;;;   window system (the primary selection is supported by SDL2 2.26 and
;;;   later); other boxes (i.e :LOCAL-SELECTION) are handled in the image by
;;;   the default methods of BASIC-PORT,
;;;
;;; - releasing the selection doesn't clear the clipboard: the data has been
;;;   copied there by the window system and may be pasted even after the sheet
;;;   is degrafted (this differs from the X11 semantics where the owner serves
;;;   the data on demand),
;;;
;;; - the clipboard holds text, so 'STRING is the only accessible lisp format;
;;;   any other format is reported as unavailable (the request aborts).
;;;
;;; NOTE libsdl2 answers a selection request by sending an event to the window
;;; of the requestor. When that window is gone by then (i.e the requestor is a
;;; clipboard manager which has already destroyed its helper window) then the X
;;; server reports an error, and because the error is read when the display
;;; connection is closed (i.e in a different phase of the SDL2 lifecycle) it is
;;; delivered to the default Xlib error handler, which kills the process. To
;;; not abort on a benign race we install our own error handler - see the
;;; section "X11 protocol errors" in the file UTILITIES.

(in-package #:eikonal.mcclim.sdl2)

;;; ---------------------------------------------------------------------------
;;; Access to the clipboard of the window system. All these operations must be
;;; performed in the SDL2 thread, because they talk with the window system.

;;; https://wiki.libsdl.org/sdl2/SDL_GetPrimarySelectionText
;;;
;;; cl-sdl2 bindings are generated for the SDL2 version the maintainer had
;;; installed, so they don't cover the primary selection API added in SDL2
;;; 2.26. We bind these three functions ourselves - the foreign library is the
;;; one which the generated bindings use (eikonal.sdl2:LIBSDL2).
(cffi:defcfun ("SDL_HasPrimarySelectionText" %sdl-has-primary-selection-text
               :library eikonal.sdl2::libsdl2) :int)
(cffi:defcfun ("SDL_GetPrimarySelectionText" %sdl-get-primary-selection-text
               :library eikonal.sdl2::libsdl2) :pointer)
(cffi:defcfun ("SDL_SetPrimarySelectionText" %sdl-set-primary-selection-text
               :library eikonal.sdl2::libsdl2) :int
  (text :string))

(defun primary-selection-supported-p ()
  "The primary selection is supported by SDL2 2.26 and later."
  (and (cffi:foreign-symbol-pointer "SDL_HasPrimarySelectionText"
                                    :library 'eikonal.sdl2::libsdl2)
       (cffi:foreign-symbol-pointer "SDL_GetPrimarySelectionText"
                                    :library 'eikonal.sdl2::libsdl2)
       (cffi:foreign-symbol-pointer "SDL_SetPrimarySelectionText"
                                    :library 'eikonal.sdl2::libsdl2)
       t))

;;; The string returned by SDL_GetClipboardText is allocated with SDL_malloc
;;; and the caller is responsible for freeing it - the cl-sdl2 binding returns
;;; both the string and the pointer, so we don't leak it.
(define-sdl2-request %selection-text (box)
  (flet ((clipboard-text ()
           (unless (zerop (eikonal.sdl2.ffi.functions:sdl-has-clipboard-text))
             (multiple-value-bind (text pointer)
                 (eikonal.sdl2.ffi.functions:sdl-get-clipboard-text)
               (prog1 text
                 (eikonal.sdl2.ffi.functions:sdl-free pointer)))))
         (primary-text ()
           (unless (primary-selection-supported-p)
             (error "The primary selection requires SDL2 2.26 or later."))
           (unless (zerop (%sdl-has-primary-selection-text))
             (let ((pointer (%sdl-get-primary-selection-text)))
               (when (cffi:null-pointer-p pointer)
                 (error "Can't read the primary selection: ~a"
                        (eikonal.sdl2.ffi.functions:sdl-get-error)))
               (unwind-protect
                    (cffi:foreign-string-to-lisp pointer)
                 (eikonal.sdl2.ffi.functions:sdl-free pointer))))))
    (ecase box
      (:clipboard (clipboard-text))
      (:primary   (primary-text)))))

(define-sdl2-request %set-selection-text (box text)
  (flet ((set-clipboard-text ()
           (unless (zerop (eikonal.sdl2.ffi.functions:sdl-set-clipboard-text text))
             (error "Can't store the text in the clipboard: ~a"
                    (eikonal.sdl2.ffi.functions:sdl-get-error))))
         (set-primary-text ()
           (unless (primary-selection-supported-p)
             (error "The primary selection requires SDL2 2.26 or later."))
           (unless (zerop (%sdl-set-primary-selection-text text))
             (error "Can't store the text in the primary selection: ~a"
                    (eikonal.sdl2.ffi.functions:sdl-get-error)))))
    (ecase box
      (:clipboard (set-clipboard-text))
      (:primary   (set-primary-text)))))

;;; ---------------------------------------------------------------------------
;;; The selection protocol. Only the boxes backed by the clipboard of the
;;; window system are specialized - everything else keeps the default
;;; (in-image) behaviour. The method for the box :PRIMARY is defined only when
;;; the linked libsdl2 supports it.

(defmacro define-clipboard-method (name (port box &rest args) &body body)
  `(progn
     (defmethod ,name ((,port sdl2-port) (,box (eql :clipboard)) ,@args)
       ,@body)
     (when (primary-selection-supported-p)
       (defmethod ,name ((,port sdl2-port) (,box (eql :primary)) ,@args)
         ,@body))))

;;; The clipboard transports text in UTF-8, but a client may also request the
;;; legacy encodings, so we advertise the same wire formats as the CLX backend.
(defparameter *utf8-text-formats* '("UTF8_STRING" "text/plain;charset=utf-8"))
(defparameter *base-text-formats* '("STRING" "text/plain"))

(defun text-format-p (wire-format)
  (member wire-format (append *utf8-text-formats* *base-text-formats*)
          :test #'string-equal))

(defun base-text-format-p (wire-format)
  (member wire-format *base-text-formats* :test #'string-equal))

(defun encodable-as-base-string-p (text)
  "Can TEXT be transported in an 8-bit encoding?"
  (every (lambda (character) (< (char-code character) 256)) text))

(define-clipboard-method port-selection-format-equal-p
    (port box sheet format-1 format-2)
  (declare (ignore port box sheet))
  (string-equal (string format-1) (string format-2)))

(define-clipboard-method port-list-selection-wire-formats
    (port box sheet lisp-format)
  (declare (ignore port box sheet))
  (if (eql lisp-format 'string)
      (append *utf8-text-formats* *base-text-formats*)
      ;; The clipboard of the window system transports the text, so any other
      ;; format may be transferred only in the image (i.e between the panes of
      ;; this application). The wire format is named after the lisp format, so
      ;; the two kinds of the transfer are distinguished.
      (list (string lisp-format))))

(define-clipboard-method port-list-selection-lisp-formats
    (port box sheet wire-format)
  (declare (ignore port box sheet))
  (when (text-format-p wire-format)
    (list 'string)))

(define-clipboard-method port-materialize-selection
    (port box sheet lisp-object lisp-format wire-format)
  (declare (ignore port box sheet))
  (if (text-format-p wire-format)
      (when (eql lisp-format 'string)
        ;; Extra-sophisticated coercion technique(!).
        (let ((text (if (stringp lisp-object)
                        lisp-object
                        (princ-to-string lisp-object))))
          (when (or (not (base-text-format-p wire-format))
                    (encodable-as-base-string-p text))
            (values text wire-format))))
      ;; A non-textual format: the object is transferred verbatim (the format
      ;; of the wire is the format of the object).
      (values lisp-object wire-format)))

(define-clipboard-method port-internalize-selection
    (port box sheet wire-object wire-format lisp-format)
  (declare (ignore port box sheet))
  (if (text-format-p wire-format)
      (when (eql lisp-format 'string)
        (let ((text (string wire-object)))
          (when (or (not (base-text-format-p wire-format))
                    (encodable-as-base-string-p text))
            (values text lisp-format))))
      ;; A non-textual format: the object is transferred verbatim, but only to
      ;; the requestor which asks for its format.
      (when (string-equal (string lisp-format) (string wire-format))
        (values wire-object lisp-format))))

(defun published-text (port box publish)
  "Return the text representing PUBLISH, or NIL if there is none.

The object is materialized with the same negotiation as the one performed when
a request is fulfilled, so the clipboard and the in-image store don't differ."
  (let ((sheet (selection-sheet publish))
        (value (selection-value publish)))
    (dolist (lisp-format (selection-formats publish))
      (dolist (wire-format (port-list-selection-wire-formats
                            port box sheet lisp-format))
        ;; Only the text may be stored in the clipboard - the other formats
        ;; are transferred in the image.
        (when (text-format-p wire-format)
          (alx:when-let ((text (port-materialize-selection
                                port box sheet value lisp-format wire-format)))
            (return-from published-text text)))))))

(define-clipboard-method port-publish-selection (port box publish)
  ;; The default method stores the action in the port and dispatches the clear
  ;; event to the previous owner. The text is additionally copied to the
  ;; clipboard, so other applications may paste it. When the published object
  ;; has no textual representation then the clipboard is emptied - a request
  ;; then aborts instead of returning the data of an unrelated application.
  (let ((result (call-next-method)))
    (handler-case
        (%set-selection-text box (or (published-text port box publish) "")
                            :synchronize t)
      (error (condition)
        ;; The action is already published in the image, so we report the
        ;; problem and keep serving requests from the image.
        (log:warn "Can't publish the selection in the clipboard: ~a"
                  condition)))
    result))

(define-clipboard-method port-request-selection (port box request)
  (flet ((paste (value format)
           (climi::distribute-terminal-selection-event
            port box request 'selection-paste-event
            :value value :format format))
         (abort-request (failure)
           (climi::distribute-terminal-selection-event
            port box request 'selection-abort-event :failure failure)))
    (flet ((serve-from-image (publish)
             "Serve the request from the object published in the image."
             (when publish
               (multiple-value-bind (value format)
                   (climi::%fulfill-selection port box publish request)
                 (when format
                   (paste value format)
                   t))))
           (serve-from-clipboard ()
             "Serve the request from the text stored in the clipboard."
             (let ((text (%selection-text box :synchronize t)))
               (if (null text)
                   (abort-request :unavailable)
                   ;; The clipboard stores the text, so a transient publish
                   ;; action stands in for a (possibly foreign) selection
                   ;; owner and the usual format negotiation is reused.
                   (multiple-value-bind (value format)
                       (climi::%fulfill-selection
                        port box
                        (make-selection-publish
                         (selection-sheet request) text '(string))
                        request)
                     (if (null format)
                         (abort-request :format)
                         (paste value format)))))))
      ;; The request action must be registered, so the terminal event can be
      ;; delivered to the requesting sheet. The default method does that as a
      ;; part of the in-image negotiation, which we perform manually.
      (let ((publish (climi::%request-selection port box request)))
        ;; The clipboard transports the text only: when the request accepts a
        ;; format which the text can't provide (i.e a presentation copied
        ;; between the panes of this application) then the object published in
        ;; the image is preferred. Otherwise the clipboard wins, because the
        ;; text may have been stored there by another application.
        (unless (and (not (member 'string (selection-formats request)))
                     (serve-from-image publish))
          (serve-from-clipboard))))))
