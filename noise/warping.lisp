;; Use one noise field to distort the coordinates of another noise field before sampling it.
;; programmed by hand, concept sourced from ChatGPT

(defparameter *warp* 8)

(defun warp-coord (noise amount x y)
  (let ((magnitude (with-seed-offset (1) (funcall noise x y)))
	(direction (* (with-seed-offset (2) (funcall noise x y)) pi 2)))
    (values (+ x (* (cos direction) magnitude amount))
	    (+ y (* (sin direction) magnitude amount)))))

(defun curl-vec (noise amount x y)
  (let* ((ep 0.001) ;; ep for epsilon
	 (dx (/ (- (funcall noise (+ x ep) y) (funcall noise (- x ep) y)) (* 2 ep)))
	 (dy (/ (- (funcall noise x (+ y ep)) (funcall noise x (- y ep))) (* 2 ep))))
    (cons (* amount dy) (* amount (- dx)))))

(defun curl-coord (noise amount x y)
  (let ((vec (curl-vec noise amount x y)))
    (cons (+ x (car vec))
	  (+ y (cdr vec)))))

(defun warp (noise amount &key (warp-noise noise) (warp-func #'warp-coord))
  (lambda (x y)
    (multiple-value-bind (ox oy) (funcall warp-func warp-noise amount x y)
      (funcall noise ox oy))))

(defun curl (noise amount &optional (warp-noise noise))
  (warp noise amount :warp-noise warp-noise :warp-func #'curl-coord))

(defun curl-noise (noise amount)
  (lambda (x y)
    (let* ((cvec (curl-coord noise amount x y))
	   (dx (- (car cvec) x))
	   (dy (- (cdr cvec) y)))
      (sqrt (+ (* dx dx) (* dy dy))))))

(defun x-slope (noise amount)
  (lambda (x y)
    (+ 0.5 (* 0.5 (car (curl-vec noise amount x y))))))

(defun y-slope (noise amount)
  (lambda (x y)
    (+ 0.5 (* 0.5 (cdr (curl-vec noise amount x y))))))

;; this anisotropic function is pure gold
(defun stretch (noise weight &optional (stretch-noise noise))
  (lambda (x y)
    (let* ((direction (* 2 pi (funcall stretch-noise x y)))
	   (lx (with-seed-offset (1) (funcall stretch-noise x y)))
	   (ly (with-seed-offset (4) (funcall stretch-noise x y)))
	   (rx (- (* lx (cos direction)) (* ly (sin direction))))
	   (ry (+ (* lx (sin direction)) (* ly (cos direction)))))
      (funcall noise
	       (+ x (* weight rx))
	       (+ y (* weight ry))))))

(defun scale (noise x-factor &optional (y-factor x-factor))
  (lambda (x y)
    (funcall noise (* x x-factor) (* y y-factor))))

(defun crease (noise)
  (lambda (x y)
    (* 2 (abs (- (funcall noise x y) 0.5)))))
