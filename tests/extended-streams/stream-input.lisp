;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;;  (c) copyright 2020 Daniel Kochmański (daniel@turtleware.eu)
;;;
;;; ---------------------------------------------------------------------------
;;;
;;; Tests for stream input.

(in-package #:eikonal.clim.tests)

(def-suite* :eikonal.clim.extended-streams.stream-input
  :in :eikonal.clim)

(test stream-read-gesture.smoke
  "Smoke test for `stream-read-gesture'."
  (let ((lame-event (make-instance 'pointer-event :sheet nil :x 0 :y 0
                                                  :modifier-state climi::+no-key+))
        (sis        (make-instance 'standard-input-stream))
        (seis       (make-instance 'standard-extended-input-stream)))
    ;; Initially nothing available.
    (is (null (climi::stream-gesture-available-p sis)))
    (is (null (climi::stream-gesture-available-p seis)))
    ;; Append characters and events.
    (finishes (climi::stream-append-gesture sis #\d))
    (signals error (climi::stream-append-gesture sis lame-event))
    (finishes (climi::stream-append-gesture seis #\d))
    (finishes (climi::stream-append-gesture seis lame-event))
    ;; Gestures available on both streams.
    (is (climi::stream-gesture-available-p sis))
    (is (climi::stream-gesture-available-p seis))
    ;; Can read characters and events.
    (is (char= #\d (stream-read-char sis)))
    (is (eql #\d (stream-read-gesture seis)))
    (is (eql lame-event (stream-read-gesture seis :peek-p t)))
    (is (eql lame-event (stream-read-gesture seis)))
    ;; Empty now, so read must time out.
    (is (null (stream-read-gesture sis :timeout 0)))
    (is (null (stream-read-gesture seis :timeout 0)))
    ;; Nothing available.
    (is (null (climi::stream-gesture-available-p sis)))
    (is (null (climi::stream-gesture-available-p seis)))))

(test seis.character-stream
  "Tests whether we can use character stream operations on SEIS."
  (let ((event (make-instance 'pointer-event :sheet nil :x 0 :y 0
                                             :modifier-state climi::+no-key+))
        (stream (make-instance 'standard-extended-input-stream)))
    ;; Append gestures [event #\d]. Char operations will skip
    ;; non-character items, so the event will be immediately removed.
    (climi::stream-append-gesture stream event)
    (climi::stream-append-gesture stream #\d)
    (is (eql (peek-char t stream) #\d))
    (is (eql (read-char stream) #\d))
    ;; The stream is empty now.
    (is (null (climi::stream-gesture-available-p stream)))
    (is (null (read-char-no-hang stream)))
    ;; READ-CHAR and PEEK-CHAR should block (stream is interactive). We test that
    ;; only on multiprocessing builds, so that we can interrupt the process.
    (when (member :clim-mp *features*)
      (let ((process (eikonal.clim.sys:make-process
                      (lambda () (peek-char t stream)))))
        (sleep .1)
        (is (not (null (eikonal.clim.sys:process-state process))))
        (when (eikonal.clim.sys:process-state process)
          (eikonal.clim.sys:destroy-process process)))
      (let ((process (eikonal.clim.sys:make-process
                      (lambda () (read-char stream)))))
        (sleep .1)
        (is (not (null (eikonal.clim.sys:process-state process))))
        (when (eikonal.clim.sys:process-state process)
          (eikonal.clim.sys:destroy-process process))))))
