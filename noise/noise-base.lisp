(defparameter *seed* 1)

; thanks Chat for pointing out that the thing I needed was just a hashing function
(defun raw (x y)
  (/ (mod (sxhash (list x y *seed*)) 10) 9))

(defmacro with-seed-offset ((offset) &body body)
  `(let ((*seed* (+ *seed* ,offset)))
     ,@body))
