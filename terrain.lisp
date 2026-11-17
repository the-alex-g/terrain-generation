(defparameter *height* 5)
(defparameter *breadth* 2)
(defparameter *custom-actions* (make-hash-table))

(defun default-elevation-algorithm (pos &optional below)
  (round (* *height* 0.5
	    (1+ (sin (* (x pos) (/ 1 *breadth*))))
	    (1+ (cos (* (y pos) (/ 1 *breadth*)))))))

(defparameter *elevation-function* #'default-elevation-algorithm)
(defparameter *blocks-los-function* (lambda (pos)
				      (> (get-elevation pos) (1+ (z pos)))))
(defparameter *can-move-function* (lambda (pos from)
				    (let ((new-elevation (get-elevation pos))
					  (old-elevation (get-elevation from)))
				      (> (abs (- new-elevation old-elevation)) 1))))
(defparameter *get-new-elevation-function* (lambda (pos from)
					     (get-elevation pos)))

(defun get-elevation (pos &optional below)
  (funcall *elevation-function* pos))

(defun blocks-los (pos)
  (funcall *blocks-los-function* pos))

(defun can-move-p (pos from)
  (funcall *can-move-function* pos from))

(defun get-new-elevation (pos from)
  (funcall *get-new-elevation-function* pos from))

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

(defun get-direction (input)
  (cond ((eq input #\a) *left*)
	((eq input #\d) *right*)
	((eq input #\w) *up*)
	((eq input #\s) *down*)))

(defun explore (&key lim trace)
  (labels ((run (pos omniscience limited)
	     (clear-screen)
	     (print-terrain :viewpoint pos :anchor (if trace pos *zero*) :all omniscience :num omniscience)
	     (format t "omniscient: ~:[f~;t~]    limited: ~:[f~;t~]    elevation: ~d~%" omniscience limited (z pos))
	     (let ((input (trivial-raw-io:read-char)))
	       (cond ((eq input #\o) (run pos (not omniscience) limited))
		     ((eq input #\l) (run pos omniscience (not limited)))
		     (t
		      (let ((new-pos (cond ((member input '(#\a #\w #\s #\d))
					    (let* ((new-pos (v+ pos (get-direction input))))
					      (if (and limited (not (can-move-p new-pos pos)))
						  pos
						  (setz new-pos (get-new-elevation new-pos pos)))))
					   ((gethash input *custom-actions* nil)
					    (funcall (gethash input *custom-actions*) pos)))))
			(when new-pos
			  (run new-pos omniscience limited))))))))
    (run (setz *zero* (get-elevation *zero*)) nil lim)))

    
