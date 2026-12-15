(defparameter *seed* 1)
(defparameter *size* 5)

; thanks Chat for pointing out that the thing I needed was just a hashing function
(defun raw (x y)
  (/ (mod (sxhash (list x y *seed*)) 100) 99))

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

(defun combine (a b weight)
  (if (functionp weight)
      (lambda (x y)
	(funcall weight x y (funcall a x y) (funcall b x y)))
      (lambda (x y)
	(+ (* (funcall a x y) (- 1 weight))
	   (* (funcall b x y) weight)))))

(defun process (noise func)
  (lambda (x y)
    (funcall func (funcall noise x y))))

(defun remap (noise min max)
  (lambda (x y)
    (lerp min max (funcall noise x y))))

(defun offset (noise a b)
  (lambda (x y)
    (funcall noise (+ x a) (+ y b))))

(defun constant (val)
  (lambda (x y) (declare (ignore x y)) val))
