(defparameter *height* 5)
(defparameter *breadth* 2)

(defun default-elevation-algorithm (pos)
  (round (* *height* 0.5
	    (1+ (sin (* (x pos) (/ 1 *breadth*))))
	    (1+ (cos (* (y pos) (/ 1 *breadth*)))))))

(defparameter *elevation-function* #'default-elevation-algorithm)
(defparameter *blocks-los-function* (lambda (pos)
				      (> (get-elevation pos) (1+ (z pos)))))

(defun get-elevation (pos)
  (funcall *elevation-function* pos))

(defun blocks-los (pos)
  (funcall *blocks-los-function* pos))

(defun has-los (from to)
  (let ((distance (round (vdist from to))))
    (or (<= distance 0)
	(flet ((get-point (s)
		 (let ((m (/ s distance)))
		   (vround (vec (lerp (x from) (x to) m)
				(lerp (y from) (y to) m)
				(lerp (z from) (z to) m))))))
	  (loop for s from 0 to distance
		never (blocks-los (get-point s)))))))

(defun print-terrain (&key (viewpoint *zero*) (anchor *zero*) (distance 10) all num)
  (apply-default-colors)
  (format t "~{~{~a~}~%~}"
	  (loop for y from (- (y anchor) distance) to (+ (y anchor) distance)
		collect (loop for x from (- (x anchor) distance) to (+ (x anchor) distance)
			      collect (let* ((pos (vec x y (get-elevation (vec x y 0))))
					     (playerp (v= viewpoint pos)))
					(if (or all (has-los viewpoint pos))
					    (apply-color (cond (playerp " @ ")
							       (num (format nil "~2d " (z pos)))
							       (t "   "))
							 (if (and num playerp)
							     (calculate-color 5 0 0)
							     (grey (+ 6 (z pos))))
							 :bg t)
					    "   "))))))

(defun explore (&key lim trace)
  (labels ((run (pos omniscience limited)
	     (clear-screen)
	     (print-terrain :viewpoint (setz pos (get-elevation pos)) :anchor (if trace pos *zero*) :all omniscience :num omniscience)
	     (format t "omniscient: ~:[f~;t~]    limited: ~:[f~;t~]~%" omniscience limited)
	     (let ((input (trivial-raw-io:read-char)))
	       (cond ((eq input #\o) (run pos (not omniscience) limited))
		     ((eq input #\l) (run pos omniscience (not limited)))
		     (t
		      (let ((new-pos (cond ((eq input #\a) (v+ pos *left*))
					   ((eq input #\d) (v+ pos *right*))
					   ((eq input #\w) (v+ pos *up*))
					   ((eq input #\s) (v+ pos *down*)))))
			(when new-pos
			  (run (if (and limited
					(let ((new-elevation (get-elevation new-pos))
					      (old-elevation (get-elevation pos)))
					  (> (abs (- new-elevation old-elevation)) 1)))
				   pos
				   new-pos)
			       omniscience limited))))))))
    (run *zero* nil lim)))
  
	    
