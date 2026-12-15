(defparameter *height* 5)
(defparameter *breadth* 2)
(defparameter *custom-actions* (make-hash-table))
(defparameter *min-elevation* 0)
(defparameter *max-elevation* 10)
(defparameter *elevation-processor* (lambda (x y)
				      (round (* *height* 0.5
						(1+ (sin (* x (/ 1 *breadth*))))
						(1+ (cos (* y (/ 1 *breadth*))))))))
(defparameter *biome-processor* (lambda (x y) (calculate-color 255 255 255)))

(defun set-elevation-processor (func)
  (setf *elevation-processor* func))

(defun get-elevation-percent (pos)
  (funcall *elevation-processor* (x pos) (y pos)))

(defun get-elevation (curr)
  (round (* *height* (if (listp curr) (get-elevation-percent curr) curr))))

(defun blocks-los (pos)
  (> (get-elevation pos) (z pos)))

(defun get-destination (pos from)
  (let ((new-elevation (get-elevation pos))
	(old-elevation (z from)))
    (if (<= (abs (- new-elevation old-elevation)) 1)
	(setz pos new-elevation)
	from)))

;; this exists to potentially allow fully 3d terrain
(defun z-range (pos)
  (list (z pos)))

(defun has-los (from to)
  (loop for z in (z-range to)
	when (let ((distance (round (vdist from (setz to z)))))
	       (or (<= distance 0)
		   (flet ((get-point (s)
			    (let ((m (/ s distance)))
			      (vround (vec (lerp (x from) (x to) m)
					   (lerp (y from) (y to) m)
					   (lerp (z from) z m))))))
		     (loop for s from 0 to distance
			   never (blocks-los (get-point s))))))
	  return z))

(defun apply-biome (r &optional (g (with-seed-offset (1) r)) (b (with-seed-offset (2) r)))
  (setf *biome-processor*
	(lambda (x y)
	  (calculate-color (if (> (funcall r x y) 0.5) 255 0)
			   (if (> (funcall g x y) 0.5) 255 0)
			   (if (> (funcall b x y) 0.5) 255 0)))))

(defun print-terrain (&key (viewpoint *zero*) (anchor *zero*) (distance 10) all num)
  (apply-default-colors)
  (format t "~{~{~a~}~%~}"
	  (loop for y from (- (y anchor) distance) to (+ (y anchor) distance)
		collect (loop for x from (- (x anchor) distance) to (+ (x anchor) distance)
 			      collect (let* ((elevation (get-elevation-percent (vec x y 0)))
					     (pos (vec x y (get-elevation elevation)))
					     (color (funcall *biome-processor* x y))
					     (playerp (v= viewpoint pos :2d t)))
					(if (or all (has-los (incz viewpoint) pos))
					    (apply-color (cond (playerp " @ ")
							       (num (format nil "~2d " (z pos)))
							       (t "   "))
							 (if (and num playerp)
							     (calculate-color 255 0 0)
							     (darken color elevation))
							 :bg t)
					    "   "))))))

(defun sample (func)
  (set-elevation-processor func)
  (print-terrain :distance 25 :all t))

(defun get-direction (input)
  (cond ((eq input #\a) *left*)
	((eq input #\d) *right*)
	((eq input #\w) *up*)
	((eq input #\s) *down*)))

(defun print-elevation (pos &key (distance 10))
  (format t "~{~a~%~}"(loop for z from *max-elevation* downto *min-elevation*
			    collect (format nil "~{~a~}"
					    (loop for x from (- (x pos) distance) to (+ (x pos) distance)
						  collect (cond ((and (= z (1+ (z pos))) (= x (x pos)))
								 " @ ")
								((<= z (get-elevation (vec x (y pos))))
								 "###")
								(t
								 "   ")))))))

(defun explore (&key lim trace (distance 10))
  (labels ((run (pos omniscience limited &key elevation)
	     (clear-screen)
	     (if elevation
		 (print-elevation pos)
		 (print-terrain :viewpoint pos :anchor (if trace pos *zero*) :all omniscience :num omniscience :distance distance))
	     (format t "omniscient: ~:[f~;t~]    limited: ~:[f~;t~]    elevation: ~d~%"
		     omniscience limited (z pos))
	     (let ((input (trivial-raw-io:read-char)))
	       (cond ((eq input #\o) (run pos (not omniscience) limited))
		     ((eq input #\l) (run pos omniscience (not limited)))
		     ((eq input #\/) (run pos omniscience limited :elevation (not elevation)))
		     ((eq input #\j)
		      (let ((direction (get-direction (trivial-raw-io:read-char))))
			(if direction
			    (let* ((new-pos (v+ pos direction))
				   (elevation (get-elevation (get-elevation-percent new-pos))))
			      (if (<= elevation (1+ (z pos)))
				  (run (setz new-pos elevation) omniscience limited)
				  (run pos omniscience limited)))
			    (run pos omniscience limited))))
		     (t
		      (let ((new-pos (cond ((member input '(#\a #\w #\s #\d))
					    (let ((new-pos (v+ pos (get-direction input))))
					      (if limited
						  (get-destination new-pos pos)
						  (setz new-pos (get-elevation new-pos)))))
					   ((gethash input *custom-actions* nil)
					    (funcall (gethash input *custom-actions*) pos)))))
			(when new-pos
			  (run new-pos omniscience limited))))))))
    (run (setz *zero* (get-elevation *zero*)) nil lim)))
