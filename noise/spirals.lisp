(defun spiral (noise)
  (lambda (x y)
    (let* ((radius
             (sqrt (+ (* x x) (* y y))))
	   
           (angle
             (atan y x))
	   
           ;; Control spiral tightness.
           (twist
             (+ angle (* radius 2)))
	   
           ;; Convert back to Cartesian coordinates.
           (sx (* radius (cos twist)))
           (sy (* radius (sin twist))))

      (funcall noise sx sy))))
