(ql:quickload :trivial-raw-io)
(load "terminal.lisp")
(load "colors.lisp")
(load "vectors.lisp")
(load "terrain.lisp")

(defun chunks (&optional follow)
  (load "chunkbase.lisp")
  (explore :trace follow))

(defun default (&optional follow)
  (load "terrain.lisp")
  (explore :trace follow))

(defun curry (fn arg)
  (lambda (&rest args)
    (apply fn arg args)))
