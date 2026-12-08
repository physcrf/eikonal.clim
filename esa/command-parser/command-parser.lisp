(cl:in-package #:eikonal.esclados.command-parser)

(defvar *extended-command-prompt*
  "The prompt used when querying the user for an extended
command. This only applies when the ESCLADOS command parser is being
used.")

;;; There is an ambiguity over what to do for parsing partial commands
;;; with certain values filled in, as might occur for keyboard
;;; shortcuts.  Either the supplied arguments should be treated as
;;; gospel and not even mentioned to the user, as we do now; or they
;;; should be treated as the default, but the user should be prompted
;;; to confirm, as we used to do.
(defun parse-one-arg (stream name ptype accept-args)
  (declare (ignore name))
  ;; this conditional doesn't feel entirely happy.  The issue is that
  ;; we could be called either recursively from an outer call to
  ;; (accept 'command), in which case we want our inner accept to
  ;; occur on the minibuffer stream not the input-editing-stream, or
  ;; from the toplevel when handed a partial command.  Maybe the
  ;; toplevel should establish an input editing context for partial
  ;; commands anyway?  Then ESCLADOS-PARSE-ONE-ARG would always be called
  ;; with an input-editing-stream.
  (let ((stream (if (eikonal.clim:encapsulating-stream-p stream)
                    (eikonal.clim:encapsulating-stream-stream stream)
                    stream)))
    (apply #'eikonal.clim:accept (eval ptype)
           :stream stream
           ;; This is fucking nuts.  FIXME: the clim spec says
           ;; ":GESTURE is not evaluated at all".  Um, but how are you
           ;; meant to tell if a keyword argument is :GESTURE, then?
           ;; The following does not actually allow variable keys:
           ;; anyone who writes (DEFINE-COMMAND FOO ((BAR 'PATHNAME
           ;; *RANDOM-ARG* ""))) and expects it to work deserves to
           ;; lose.
           ;;
           ;; FIXME: this will do the wrong thing on malformed accept
           ;; arguments, such improper lists or those with an odd
           ;; number of keyword arguments.  I doubt that
           ;; DEFINE-COMMAND is checking the syntax, so we probably
           ;; should.
           (loop for (key val) on accept-args by #'cddr
                 unless (eq key :gesture)
                 collect key and collect (eval val)))))

(defun maybe-clear-input (stream)
  (let ((gesture (eikonal.clim:read-gesture :stream stream :peek-p t :timeout 0)))
    (when (and gesture (or (eikonal.clim:delimiter-gesture-p gesture)
                           (eikonal.clim:activation-gesture-p gesture)))
      (eikonal.clim:read-gesture :stream stream))))

(defun command-parser (eikonal.clim:command-table stream)
  (let ((command-name nil))
    (eikonal.clim:with-delimiter-gestures
        (eikonal.clim:*command-name-delimiters* :override t)
      ;; While reading the command name we want use the history of
      ;; the (accept 'command ...) that's calling this function.
      ;;
      ;; FIXME: does this :history nil actually achieve the above?
      (setq command-name
            (eikonal.clim:accept
             `(eikonal.clim:command-name :command-table ,eikonal.clim:command-table)
             :stream (eikonal.clim:encapsulating-stream-stream stream)
             :prompt *extended-command-prompt*
             :prompt-mode :raw :history nil))
      (maybe-clear-input stream))
    (eikonal.clim:with-delimiter-gestures
        (eikonal.clim:*command-argument-delimiters* :override t)
      (let* ((required-args (eikonal.clim:command-required-args command-name))
             (keyword-args (eikonal.clim:command-keyword-args command-name)))
        ;; keyword arguments not yet supported
        (declare (ignore keyword-args))
        (let ((result '()))
          ;; only required args for now.
          (dolist (arg required-args (cons command-name (nreverse result)))
            (destructuring-bind (name ptype &rest args) arg
              (push (parse-one-arg stream name ptype args) result)
              (maybe-clear-input stream))))))))

(defun partial-command-parser
    (eikonal.clim:command-table stream eikonal.clim:command position
     &optional numeric-argument)
  (declare (ignore eikonal.clim:command-table position))
  (let ((command-name (car eikonal.clim:command))
	(command-args (cdr eikonal.clim:command)))
    (eikonal.clim:with-delimiter-gestures
        (eikonal.clim:*command-argument-delimiters* :override t)
      (let ((required-args (eikonal.clim:command-required-args command-name)))
        (if (not (eikonal.clim:command-parser-p command-name))
            ;; `command' is not a real command! Well, we can still
            ;; replace numeric argument markers.
            (eikonal.clim:substitute-numeric-argument-marker
             eikonal.clim:command numeric-argument)
            (let ((keyword-args nil))
              ;; keyword arguments not yet supported
              (declare (ignore keyword-args))
              (let ((result '())
                    (arg-parsed nil))
                ;; only required args for now.
                (do* ((required-args required-args (cdr required-args))
                      (arg (car required-args) (car required-args))
                      (command-args command-args (cdr command-args))
                      (command-arg (car command-args) (car command-args)))
                     ((null required-args)
                      (cons command-name (nreverse result)))
                  (destructuring-bind (name ptype &rest args) arg
                    (push (cond ((eq command-arg
                                     eikonal.clim:*unsupplied-argument-marker*)
                                 (setf arg-parsed t)
                                 (parse-one-arg stream name ptype args))
                                ((eq command-arg
                                     eikonal.clim:*numeric-argument-marker*)
                                 (or numeric-argument (getf args :default)))
                                (t (eval command-arg)))
                          result)
                    (when arg-parsed
                      (maybe-clear-input stream)))))))))))
