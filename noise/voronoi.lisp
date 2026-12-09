(load "/home/the-alex-g/projects/terrain-generation/noise/noise-base.lisp")

;; Generate deterministic 2D Voronoi noise in the range [0, 1].
;; Courtesy of Chat.
(defun voronoi (x y)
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

(defun weighted-voronoi (x y)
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
	  (let* ((base (+ 0.5 (* 0.5 (with-seed-offset (1) (raw (+ x ox) (+ y oy))))))
		 (weight (- 1 (* base base))))
            (multiple-value-bind (px py) (offset-point (+ cell-x ox)
						       (+ cell-y oy))
              (setf min-distance
                    (min min-distance
			 (* weight (squared-distance x y px py))))))))

      ;; Normalize the distance into [0, 1].
      (min 1 (/ (sqrt min-distance) (sqrt 2))))))
  
