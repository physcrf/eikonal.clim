;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;;  (c) Copyright 2022 by Daniel Kochmański <daniel@turtleware.eu>
;;;
;;; ---------------------------------------------------------------------------
;;;
;;; Standard keys
;;;
;;; In this file we define the standard set of key names that must be uniform
;;; between backends - they are denoted by keywords. Key names correspond to
;;; real keys unaffected by the modifier state. The standardized keys are
;;; keywords with the following names:
;;;
;;; letters     A B C D E F G H I J K L M N O P Q R S T U V W X Y Z
;;; digits      0 1 2 3 4 5 6 7 8 9
;;; misc        ! " # $ % & ' ( ) * + , - . / : ; < = > ? @ [ \ ] ^ _ ` { | } ~
;;; mod keys    LSHIFT LCTRL LMETA LALT LSUPER LHYPER
;;;             RSHIFT RCTRL RMETA RALT RSUPER RHYPER
;;; lock keys   MODE-SWITCH NUM-LOCK CAPS-LOCK SCROLL-LOCK
;;; navigation  UP DOWN LEFT RIGHT PAGE-UP PAGE-DOWN HOME END MENU
;;; editing     RETURN BACKSPACE INSERT DELETE ESCAPE TAB SPACE
;;;
;;; Examples: :a :x :|3| :! :|,| :control-left :caps-lock :backspace
;;;
;;; Other key names should be symbols interned in a backend-specific package.

;;; Implementation details (relevant to backend developers):
;;; 
;;; The keyboard event is intialized with the KEY-NAME and the MODIFIER-STATE.
;;; Backend may optionally provide the initialization argument KEY-CHARACTER
;;; to provide an argument KEY-CHARACTER being a result of combining KEY-NAME
;;; with the MODIFIER-STATE under the current layout. If KEY-CHARACTER is
;;; _not_ supplied then CLIM will try to perform a minimal translation:
;;;
;;; - [ none] letter, digit or misc - the corresponding character
;;; - [ none] :return #\Newline
;;; - [shift] letter - upcase letter character
;;; - [shift] digit or some of the interpunction
;;;           :|0| #\)    :|'| #\"    :|=| #\+
;;;           :|1| #\!    :|,| #\<
;;;           :|2| #\@    :|-| #\_
;;;           :|3| #\#    :|.| #\>
;;;           :|4| #\$    :|/| #\?
;;;           :|5| #\%    :|;| #\:
;;;           :|6| #\^    :|[| #\{
;;;           :|7| #\&    :|\| #\|
;;;           :|8| #\*    :|]| #\}
;;;           :|9| #\(    :|`| #\~
;;;
;;; Other combinations won't be translated to any character. If the backend
;;; decides to provide its own character value then CLIM won't override it,
;;; so the programmer should not rely on this translation. If the backend
;;; supports alternative keyboard layouts, then for example :y may yield #\z.
;;;
;;; This is an important clue - key names represent a physical layout of the
;;; keyboard while characters represent the logical layout. Depending on the
;;; scenario we want to define a gesture on a physical key or on a character:
;;;
;;;     (define-gesture-name :abort          :keyboard  (:c  :control))
;;;     (define-gesture-name :possibilities  :keyboard  (#\? :control))
;;;

(in-package #:eikonal.clim.internals)

(defconstant +no-key+         #x0000)
(defconstant +shift-key+      #x0100)
(defconstant +control-key+    #x0200)
(defconstant +meta-key+       #x0400)   ; casually mapped from ALT-L
(defconstant +super-key+      #x0800)   ; "alien" key (or "win", "cmd")
(defconstant +hyper-key+      #x1000)   ; yet have to see it being used
(defconstant +alt-key+        #x2000)   ; not exported (hence not used)

(defparameter *keysym-from-code* (make-hash-table))
(defparameter *keysym-from-name* (make-hash-table))

(defstruct (keysym (:constructor make-keysym
                       (keycode keyname character shift-character)))
  keycode keyname character shift-character)

(defmacro define-keysym (keyname keycode &optional character shift-character)
  `(let ((keysym (make-keysym ,keycode ,keyname ,character ,shift-character)))
     (when ,keyname
       (setf (gethash ,keyname *keysym-from-name*) keysym))
     (when ,keycode
       (setf (gethash ,keycode *keysym-from-code*) keysym))
     t))

(defun find-keysym (code-or-name)
  (etypecase code-or-name
    (integer (gethash code-or-name *keysym-from-code*))
    (symbol  (gethash code-or-name *keysym-from-name*))))

(defun find-keysym-keyname (code-or-name)
  (when-let ((keysym (find-keysym code-or-name)))
    (keysym-keyname keysym)))

(defun find-keysym-keycode (code-or-name)
  (when-let ((keysym (find-keysym code-or-name)))
    (keysym-keycode keysym)))

(defun find-keysym-character (code-or-name mod-state)
  (when-let ((keysym (find-keysym code-or-name)))
    (if (zerop (logand mod-state +shift-key+))
        (keysym-character keysym)
        (keysym-shift-character keysym))))

(macrolet ((defalpha ()
             `(progn
                ,@(loop for lower-code from (char-code #\a) upto (char-code #\z)
                        for upper-code from (char-code #\A) upto (char-code #\Z)
                        for lower-char = (code-char lower-code)
                        for upper-char = (code-char upper-code)
                        for key-code = lower-code
                        for key-name = (make-keyword (string upper-char))
                        collect `(define-keysym ,key-name ,key-code ,lower-char ,upper-char))))
           (defmisc ()
             `(progn
                ,@(loop for misc-a across "`-=[]\\;',./"
                        for misc-b across "~_+{}|:\"<>?"
                        for key-code = (char-code misc-a)
                        for key-name = (make-keyword (string misc-a))
                        collect `(define-keysym ,key-name ,key-code ,misc-a ,misc-b))))
           ;; 数字键：本文件头 §"digits 0 1 2 3 4 5 6 7 8 9" 与 §"[shift] digit"
           ;; 早就把它们列进标准键名了（`:|2| #\@'、`:|6| #\^'…），但下面这几支宏
           ;; 从来没定义过它们，于是：
           ;;
           ;;   * `FIND-KEYSYM-CHARACTER' 对 digit 永远给 NIL；
           ;;   * 后端在**命令修饰键**按住时靠它补字符
           ;;     （见 `backends/sdl2/keyboard.lisp' 的
           ;;     `KEYBOARD-EVENT-CHARACTER-FROM-KEY'：没有 :TEXTINPUT 可等），
           ;;    而 Ctrl 正好压掉 :TEXTINPUT；
           ;;   * 结果 C-S-2 的事件既没有字符、键名又是 :|2|，既匹配不到 (#\@ :control)
           ;;     这个绑定，消息也只能写成一个不是用户按过的名字（2026-12-07 作者报
           ;;     「按 C-S-2，提示 C-2 没有绑定」）。
           ;;
           ;; 只补表，不动规则：没有修饰键时 `KEY-PRODUCES-TEXT-P' 为真，后端照样
           ;; 不补字符、字符仍由 :TEXTINPUT 交上来，所以普通打字不会重复插入。
           (defdigits ()
             `(progn
                ,@(loop for digit across "0123456789"
                        for shifted across ")!@#$%^&*("
                        for key-code = (char-code digit)
                        for key-name = (make-keyword (string digit))
                        collect `(define-keysym ,key-name ,key-code ,digit ,shifted))))
           (defedit ()
             `(progn
                ,@(loop for char in `(#\backspace #\tab #\return #\space #\delete #\escape)
                        for key-code = (char-code char)
                        for key-name = (make-keyword (string-upcase (char-name char)))
                        collect `(define-keysym ,key-name ,key-code ,char ,char))))
           ;;; Keysyms below are defined only to document known symbols in code,
           ;;; key codes are entirely depend on the backend.
           (defmods ()
             `(progn
                ,@(loop for key-name in '(:lshift :lctrl :lmeta :lalt :lsuper :lhyper
                                          :rshift :rctrl :rmeta :ralt :rsuper :rhyper)
                        collect `(define-keysym ,key-name nil nil nil))))
           (deflock ()
             `(progn
                ,@(loop for key-name in '(:scroll-lock :num-lock :mode-switch :caps-lock)
                        collect `(define-keysym ,key-name nil nil nil))))
           (defnavi ()
             `(progn
                ,@(loop for key-name in '(:up :down :left :right  :menu
                                          :page-up :page-down :home :end :insert :delete)
                        collect `(define-keysym ,key-name nil nil nil))))
           (deffuns ()
             `(progn
                ,@(loop for i from 1 upto 24
                        for key-name = (make-keyword (format nil "F~D" i))
                        collect `(define-keysym ,key-name nil nil nil)))))
  (defalpha)
  (defmisc)
  (defdigits)
  (defedit)
  (defmods)
  (deflock)
  (defnavi)
  (deffuns))

(defun compute-keyboard-event-character (key-code key-name modifier-state)
  (find-keysym-character (or key-code key-name) modifier-state))
