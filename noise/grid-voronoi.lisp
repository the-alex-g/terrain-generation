;; Use one noise field to distort the coordinates of another noise field before sampling it.
;; programmed by hand, concept sourced from ChatGPT

(load "/home/the-alex-g/projects/terrain-generation/noise/basic-grid-noise.lisp")

(defparameter *warp* 8)

(defun warp-coord (noise x y)
  (let ((magnitude (with-seed-offset (1) (funcall noise x y)))
	(direction (* (with-seed-offset (2) (funcall noise x y)) pi 2)))
    (cons (+ x (* (cos direction) magnitude *warp*))
	  (+ y (* (sin direction) magnitude *warp*)))))

(defun voronoi (noise x y)
  (let ((warped-coord (warp-coord noise x y)))
    (funcall noise (car warped-coord) (cdr warped-coord))))
