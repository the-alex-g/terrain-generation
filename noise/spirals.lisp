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

(defun voronoi-spiral (x y)
  (setf x (/ x *size*))
  (setf y (/ y *size*))
  (labels ((offset-point (ix iy)
             (values (+ ix (raw ix iy))
		     (+ iy (raw (+ ix 15731) (+ iy 789221)))))
	   (squared-distance (x1 y1 x2 y2)
             (+ (expt (- x1 x2) 2)
		(expt (- y1 y2) 2))))
    (let* ((cell-x (floor x))
           (cell-y (floor y))
           (min-distance most-positive-double-float))

      ;; Search neighboring cells for the nearest feature point.
      (loop for oy from -1 to 1 do
        (loop for ox from -1 to 1 do
          (multiple-value-bind (px py) (offset-point (+ cell-x ox)
						     (+ cell-y oy))
            (setf min-distance
                  (min min-distance
                       (squared-distance x y px py))))))

      ;; Normalize the distance into [0, 1].
      (min 1 (/ (sqrt min-distance) (sqrt 2))))))
