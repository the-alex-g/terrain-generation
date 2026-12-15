(defparameter *cursor-offset* '(2 . 2))
(defparameter *terminal-size* '(80 . 31))

(defun escape-code (code &rest args)
  (format t "~c[~{~d~^;~}~c" #\esc args code))

(defun move-cursor-vertical (lines)
  (if (> lines 0)
      (escape-code #\B lines)
      (escape-code #\A (abs lines))))

(defun move-cursor-horizontal (columns)
  (if (> columns 0)
      (escape-code #\C columns)
      (escape-code #\D (- columns))))

(defun position-cursor (x y)
  (escape-code #\H y x))

(defun clear-screen ()
  (escape-code #\J 2)
  (position-cursor 0 0))

(defun cursor-home ()
  (move-cursor-horizontal (- (car *terminal-size*))))

(defun clear-line ()
  (cursor-home)
  (format t "~,,v,' a" (car *terminal-size*) "")
  (cursor-home))

(defmacro with-cursor-saved (&body body)
  `(progn (escape-code #\s)
	  (unwind-protect
	       (progn ,@body)
	    (escape-code #\u))))

(defmacro with-color ((&rest codes) &body body)
  `(progn
     ,(if (listp codes)
	  `(apply #'escape-code #\m ',codes)
	  `(escape-code #\m ,codes))
     (unwind-protect
	  (progn ,@body)
       (escape-code #\m 0))))

(defun apply-default-colors (&optional (destination t))
  (format destination "~c[40;37m" #\esc))

(defun apply-color (arg color &key bg destination)
  (format destination "~c[~d;2;~{~d~^;~}m~a~0@*~c[40;37m" #\esc
	  (if bg 48 38) color arg))
