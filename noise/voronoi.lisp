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

;; Wavelength (in unit cells) of the continuous density field used by
;; VORONOI-MIXED; larger gives smoother, broader transitions between sizes.
(defparameter *voronoi-density-scale* 6)

;; Distance metric and feature-point placement shared by the variable-size
;; variants below.
(defun voronoi-squared-distance (x1 y1 x2 y2)
  (+ (expt (- x1 x2) 2)
     (expt (- y1 y2) 2)))

(defun voronoi-feature-point (cx cy detail sx sy)
  "Feature point of sub-cell (sx, sy) inside unit cell (cx, cy) at DETAIL,
jittered within its own 1/n x 1/n sub-cell so dense points stay local and
form genuinely small cells."
  (let* ((n (expt 2 detail))
         (w (/ 1.0 n))
         (jx (with-seed-offset ((+ 11 (* 8 detail)))
               (raw (+ cx (* 4093 sx)) (+ cy (* 8191 sy)))))
         (jy (with-seed-offset ((+ 23 (* 8 detail)))
               (raw (+ cx 15731 (* 4093 sx))
                    (+ cy 789221 (* 8191 sy))))))
    (values (+ cx (* (+ sx jx) w))
            (+ cy (* (+ sy jy) w)))))

(defun voronoi-nearest-distance (x y detail-of)
  "Squared distance from (x y), in cell units, to the nearest feature
point.  DETAIL-OF maps a unit cell (cx cy) to its detail level."
  (let* ((cell-x (floor x))
         (cell-y (floor y))
         (min-distance most-positive-double-float))
    (loop for oy from -1 to 1 do
      (loop for ox from -1 to 1 do
        (let* ((cx (+ cell-x ox))
               (cy (+ cell-y oy))
               (detail (funcall detail-of cx cy))
               (n (expt 2 detail)))
          (loop for sy below n do
            (loop for sx below n do
              (multiple-value-bind (px py)
                  (voronoi-feature-point cx cy detail sx sy)
                (setf min-distance
                      (min min-distance
                           (voronoi-squared-distance x y px py)))))))))
    min-distance))

;; Voronoi noise whose cells vary strongly in size.  A low-frequency field
;; assigns each region a "detail" level; higher detail packs more feature
;; points into a unit cell, producing smaller cells there.
(defun voronoi-varied (x y)
  (setf x (/ x *size*))
  (setf y (/ y *size*))
  (min 1 (/ (sqrt (voronoi-nearest-distance
                   x y
                   (lambda (cx cy)
                     (let ((v (with-seed-offset (7)
                                (raw (floor (/ cx *voronoi-density-region*))
                                     (floor (/ cy *voronoi-density-region*))))))
                       (min *voronoi-max-detail*
                            (floor (* v (+ 1 *voronoi-max-detail*))))))))
            (sqrt 2))))

;; Voronoi noise whose cells vary in size with the sizes mixed together.
;; Detail is read from a continuous value-noise field, so neighboring cells
;; share correlated density and small/large cells intermingle organically
;; rather than forming square patches.
(defun voronoi-mixed (x y)
  (setf x (/ x *size*))
  (setf y (/ y *size*))
  (labels ((density-value (cx cy)
             (let* ((s *voronoi-density-scale*)
                    (gx (/ cx s))
                    (gy (/ cy s))
                    (ix (floor gx))
                    (iy (floor gy))
                    (dx (- gx ix))
                    (dy (- gy iy)))
               (let ((tl (raw ix iy))
                     (tr (raw (1+ ix) iy))
                     (bl (raw ix (1+ iy)))
                     (br (raw (1+ ix) (1+ iy))))
                 (+ (* tl (- 1 dx) (- 1 dy))
                    (* tr dx (- 1 dy))
                    (* bl (- 1 dx) dy)
                    (* br dx dy)))))
           (density-detail (cx cy)
             (min *voronoi-max-detail*
                  (floor (* (density-value cx cy)
                            (+ 1 *voronoi-max-detail*))))))
    (min 1 (/ (sqrt (voronoi-nearest-distance x y #'density-detail))
              (sqrt 2)))))
  
