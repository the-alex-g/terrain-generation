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

;; Size (in unit cells) of a region of constant feature-point density.
(defparameter *voronoi-density-region* 4)

;; Maximum subdivision of a unit cell: 2^detail feature points per axis,
;; so cells shrink to 1/2^detail their normal size in dense regions.
(defparameter *voronoi-max-detail* 2)

;; Voronoi noise whose cells vary strongly in size.  A low-frequency field
;; assigns each region a "detail" level; higher detail packs more feature
;; points into a unit cell, producing smaller cells there.
(defun voronoi-varied (x y)
  (setf x (/ x *size*))
  (setf y (/ y *size*))
  (labels ((density-detail (cx cy)
             ;; Detail level (0..*voronoi-max-detail*) for the region
             ;; containing unit cell (cx, cy).
             (let ((v (with-seed-offset (7) (raw cx cy))))
               (min *voronoi-max-detail*
                    (floor (* v (+ 1 *voronoi-max-detail*))))))
           (squared-distance (x1 y1 x2 y2)
             (+ (expt (- x1 x2) 2)
		(expt (- y1 y2) 2)))
           (feature-point (cx cy detail sx sy)
             ;; Feature point of sub-cell (sx, sy) inside unit cell (cx, cy),
             ;; jittered within its own 1/n x 1/n sub-cell so dense points
             ;; stay local and form genuinely small cells.
             (let* ((n (expt 2 detail))
                    (w (/ 1.0 n))
                    (jx (with-seed-offset ((+ 11 (* 8 detail)))
                          (raw (+ cx (* 4093 sx)) (+ cy (* 8191 sy)))))
                    (jy (with-seed-offset ((+ 23 (* 8 detail)))
                          (raw (+ cx 15731 (* 4093 sx))
                               (+ cy 789221 (* 8191 sy))))))
               (values (+ cx (* (+ sx jx) w))
                       (+ cy (* (+ sy jy) w))))))
    (let* ((cell-x (floor x))
           (cell-y (floor y))
           (min-distance most-positive-double-float))

      ;; Search neighboring unit cells for the nearest feature point; each
      ;; unit cell holds 1, 4, 16, ... points depending on its detail level.
      (loop for oy from -1 to 1 do
        (loop for ox from -1 to 1 do
          (let* ((cx (+ cell-x ox))
                 (cy (+ cell-y oy))
                 (detail (density-detail (floor (/ cx *voronoi-density-region*))
                                         (floor (/ cy *voronoi-density-region*))))
                 (n (expt 2 detail)))
            (loop for sy below n do
              (loop for sx below n do
                (multiple-value-bind (px py) (feature-point cx cy detail sx sy)
                  (setf min-distance
                        (min min-distance
                             (squared-distance x y px py)))))))))

      ;; Every unit cell still holds at least one point, so the nearest
      ;; point is at most sqrt(2) away and the original normalizer holds.
      (min 1 (/ (sqrt min-distance) (sqrt 2))))))
  
