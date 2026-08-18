(defmacro setup-brainfuck ()
  '(progn
    (defconstant +buffer-size+ 30000)
    (defvar *buffer* (make-array +buffer-size+ :initial-element 0))
    (defvar *current-cursor* 0)

    (declaim (ftype (function ()) cursor-left))
    (defun cursor-left ()
      "<"
      (when (< 0 *current-cursor*)
        (decf *current-cursor*)))

    (declaim (ftype (function ()) cursor-right))
    (defun cursor-right ()
      ">"
      (when (> +buffer-size+ *current-cursor*)
        (incf *current-cursor*)))

    (declaim (ftype (function ()) inc-by-one))
    (defun inc-by-one ()
      "+"
      (incf (aref *buffer* *current-cursor*))
      (when (> (aref *buffer* *current-cursor*) 255)
        (setf (aref *buffer* *current-cursor*) 0)))

    (declaim (ftype (function ()) dec-by-one))
    (defun dec-by-one ()
      "-"
      (decf (aref *buffer* *current-cursor*))
      (when (< (aref *buffer* *current-cursor*) 0)
        (setf (aref *buffer* *current-cursor*) 255)))

    (declaim (ftype (function ()) display))
    (defun display ()
      "."
      (write-char (code-char (aref *buffer* *current-cursor*)) *standard-output*))

    (declaim (ftype (function ()) input))
    (defun input ()
      ","
      (setf (ared *buffer* *current-cursor*) (char-code (read-char))))

    (declaim (ftype (function () fixnum) get-current))
    (defun get-current ()
      "The current value in the buffer"
      (aref *buffer* *current-cursor*))



    ;; Reader macros
    (defun brainfuck-plus (stream char)
      (declare (ignore stream)
               (ignore char))
      `(inc-by-one))

    (defun brainfuck-dot (stream char)
      (declare (ignore stream)
               (ignore char))
      `(display))

    (defun brainfuck-comma (stream char)
      (declare (ignore stream)
               (ignore char))
      `(input))

    (defun brainfuck-left (stream char)
      (declare (ignore stream)
               (ignore char))
      `(cursor-left))

    (defun brainfuck-right (stream char)
      (declare (ignore stream)
               (ignore char))
      `(cursor-right))

    (defun brainfuck-loop-start (stream char)
      (declare (ignore stream)
               (ignore char))
      `(loop until (= (get-current) 0)
             do
             ,@(read-delimited-list #\] stream t)))

    (defun brainfuck-minus (stream char)
      (declare (ignore stream)
               (ignore char))
      `(dec-by-one))

    (defun ignore_all (allowed-chars &optional (base-readtable *readtable*))
      (let ((rt (copy-readtable base-readtable)))
        (loop for code from 0 below char-code-limit
              for char = (code-char code)
              when (and char (not (member char allowed-chars :test #'char=)))
                do (set-syntax-from-char char #\Space rt))
        rt))

    (set-macro-character #\+ #'brainfuck-plus)
    (set-macro-character #\. #'brainfuck-dot)
    (set-macro-character #\, #'brainfuck-comma)
    (set-macro-character #\< #'brainfuck-left)
    (set-macro-character #\> #'brainfuck-right)
    (set-macro-character #\[ #'brainfuck-loop-start)
    (set-macro-character #\- #'brainfuck-minus)
    (setf *readtable* (ignore_all '(#\+ #\. #\< #\> #\[ #\] #\-)))))
