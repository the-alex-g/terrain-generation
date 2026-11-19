(defparameter *world* (make-hash-table :test #'equal :size 9))
(defparameter *chunksize* 21)

(defmacro with-chunk ((chunkname pos) &rest body)
  (let ((chunkpos (gensym)))
    `(let* ((,chunkpos (get-chunk-pos ,pos))
	    (,chunkname (gethash ,chunkpos *world* (make-chunk ,chunkpos))))
       ,@body)))

(defun get-chunk-pos (pos)
  (setz (vfloor (v/ pos *chunksize*)) 0))

(defun initialize-column (x y chunk)
  (let ((pos (vec x y)))
    (setf (gethash pos chunk) (default-elevation-algorithm pos))))

(defun make-chunk (pos)
  (unless (gethash pos *world* nil)
    (format t "making chunk at pos ~a~%" pos)
    (let ((chunk (make-hash-table :test #'equal :size 4410)))
      (loop for x from (* (x pos) *chunksize*) to (+ (* (x pos) *chunksize*) *chunksize*)
	    do (loop for y from (* (y pos) *chunksize*) to (+ (* (y pos) *chunksize*) *chunksize*)
		     do (initialize-column x y chunk)))
      (setf (gethash pos *world*) chunk))))

(defun get-chunk-elevation (chunk pos)
  (gethash (setz pos 0) chunk))

(setf *elevation-function*
      (lambda (pos &optional below)
	(with-chunk (chunk pos)
	  (get-chunk-elevation chunk (setz pos (or below *max-elevation*))))))
