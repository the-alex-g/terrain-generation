(defparameter *seed* 1)
(defparameter *size* 5)

; thanks Chat for pointing out that the thing I needed was just a hashing function
(defun raw (x y)
  (/ (mod (sxhash (list x y *seed*)) 10) 9))

(defmacro with-seed-offset ((offset) &body body)
  `(let ((*seed* (+ *seed* ,offset)))
     ,@body))

(defmacro compose (noise octaves lacunarity persistence)
  `(lambda (x y)
     (/ (+ ,@(loop for octave below octaves
		   collect (let ((frequency (expt lacunarity octave))
				 (weight (expt persistence octave)))
			     `(* (,noise (/ x ,frequency) (/ y ,frequency)) ,weight))))
	,(/ (- 1 (expt persistence octaves)) (- 1 persistence)))))

(defun invert (noise)
  (lambda (x y)
    (- 1 (funcall noise x y))))
