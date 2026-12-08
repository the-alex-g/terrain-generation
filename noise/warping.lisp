;; Use one noise field to distort the coordinates of another noise field before sampling it.
;; programmed by hand, concept sourced from ChatGPT

(load "/home/the-alex-g/projects/terrain-generation/noise/noise-base.lisp")

(defparameter *warp* 8)

(defun warp-coord (noise amount x y)
  (let ((magnitude (with-seed-offset (1) (funcall noise x y)))
	(direction (* (with-seed-offset (2) (funcall noise x y)) pi 2)))
    (cons (+ x (* (cos direction) magnitude amount))
	  (+ y (* (sin direction) magnitude amount)))))

(defun curl-coord (noise amount x y)
  (let* ((ep 0.001) ;; ep for epsilon
	 (dx (/ (- (funcall noise (+ x ep) y) (funcall noise (- x ep) y)) (* 2 ep)))
	 (dy (/ (- (funcall noise x (+ y ep)) (funcall noise x (- y ep))) (* 2 ep))))
    (cons (+ x (* dy amount))
	  (+ y (* (- dx) amount)))))

(defun warped (noise amount &key (warp-noise noise) (warp-func #'warp-coord))
  (lambda (x y)
    (let ((warped-coord (funcall warp-func warp-noise amount x y)))
      (funcall noise (car warped-coord) (cdr warped-coord)))))

(defun curl-noise (noise amount)
  (lambda (x y)
    (let* ((cvec (curl-coord noise amount x y))
	   (dx (- (car cvec) x))
	   (dy (- (cdr cvec) y)))
      (sqrt (+ (* dx dx) (* dy dy))))))
