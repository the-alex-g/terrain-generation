(load "/home/the-alex-g/projects/terrain-generation/noise/noise-base.lisp")

;; Voronoi noise whose cells vary in size, with the sizes mixed together.
;; MAX-DETAIL is the maximum subdivision of a unit cell: each unit cell packs
;; 2^detail feature points per axis, so dense cells shrink to 1/2^max-detail
;; their normal size.  DENSITY-SCALE is the wavelength (in unit cells) of the
;; continuous density field that sizes the cells; larger gives smoother,
;; broader transitions between sizes.
(defun generic-voronoi (x y max-detail density-scale)
  (setf x (/ x *size*))
  (setf y (/ y *size*))
  (labels ((density-value (cx cy)
             (let* ((gx (/ cx density-scale))
                    (gy (/ cy density-scale))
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
             (min max-detail
                  (floor (* (density-value cx cy)
                            (+ 1 max-detail)))))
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
                       (+ cy (* (+ sy jy) w)))))
           (nearest-distance (x y detail-of)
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
                             (feature-point cx cy detail sx sy)
                           (setf min-distance
                                 (min min-distance
                                      (squared-distance x y px py)))))))))
               min-distance)))
    (min 1 (/ (sqrt (nearest-distance x y #'density-detail))
              (sqrt 2)))))

(defun voronoi (&optional (detail 0) (density 6))
  (lambda (x y)
    (generic-voronoi x y detail density)))
