(defparameter *min-elevation* 0)
(defparameter *max-elevation* 10)
(defparameter *world* (make-hash-table :test #'equal :size 9))

(defun get-chunk-pos (pos)
  (setz (vfloor (v/ pos 21)) 0))

(defun make-chunk (pos)
  (unless (gethash pos *world* nil)
    (format t "making chunk at pos ~a~%" pos)
    (let ((chunk (make-hash-table :test #'equal :size 4410)))
      (loop for x from (* (x pos) 21) to (+ (* (x pos) 21) 21)
	    do (loop for y from (* (y pos) 21) to (+ (* (y pos) 21) 21)
		     do (loop for z from *min-elevation* to (default-elevation-algorithm (vec x y 0))
			      do (setf (gethash (vec x y z) chunk) 'stone))))
      (setf (gethash pos *world*) chunk))))

(defun get-chunk-elevation (chunk pos)
  (cond ((<= (z pos) *min-elevation*)
	 *min-elevation*)
	((gethash pos chunk nil)
	 (z pos))
	(t (get-chunk-elevation chunk (setz pos (1- (z pos)))))))

(setf *elevation-function*
      (lambda (pos)
	(let* ((chunkpos (get-chunk-pos pos))
	       (chunk (gethash chunkpos *world* (make-chunk chunkpos))))
	  (get-chunk-elevation chunk (setz pos *max-elevation*)))))

(setf *blocks-los-function*
      (lambda (pos)
	(let* ((chunkpos (get-chunk-pos pos))
	       (chunk (gethash chunkpos *world* (make-chunk chunkpos))))
	  (gethash (setz pos (1+ (z pos))) chunk nil))))
