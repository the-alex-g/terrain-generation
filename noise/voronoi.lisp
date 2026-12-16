(load "/home/the-alex-g/projects/terrain-generation/noise/noise-base.lisp")
(load "/home/the-alex-g/projects/terrain-generation/noise/perlin.lisp")

;; --- Shared helpers -------------------------------------------------------

(defun voronoi-squared-distance (x1 y1 x2 y2)
  (+ (expt (- x1 x2) 2)
     (expt (- y1 y2) 2)))

(defun voronoi-feature-point (cx cy detail sx sy &optional (jitter 1))
  "Feature point of sub-cell (sx, sy) inside unit cell (cx, cy) at DETAIL,
jittered within its own 1/n x 1/n sub-cell so dense points stay local and
form genuinely small cells.  JITTER (0..1) is the fraction of the sub-cell the
point varies over, centered: 1 = full jitter, 0 = fixed at the sub-cell center."
  (let* ((n (expt 2 detail))
         (w (/ 1.0 n))
         (joff (* 0.5 (- 1 jitter)))
         (jx (with-seed-offset ((+ 11 (* 8 detail)))
               (raw (+ cx (* 4093 sx)) (+ cy (* 8191 sy)))))
         (jy (with-seed-offset ((+ 23 (* 8 detail)))
               (raw (+ cx 15731 (* 4093 sx))
                    (+ cy 789221 (* 8191 sy))))))
    (values (+ cx (* (+ sx joff (* jitter jx)) w))
            (+ cy (* (+ sy joff (* jitter jy)) w)))))

(defun voronoi-density-detail (cx cy max-detail density-scale)
  "Detail level (0..MAX-DETAIL) for unit cell (CX, CY), read from a
continuous value-noise field of wavelength DENSITY-SCALE."
  (let* ((gx (/ cx density-scale))
         (gy (/ cy density-scale))
         (ix (floor gx))
         (iy (floor gy))
         (dx (- gx ix))
         (dy (- gy iy))
         (tl (raw ix iy))
         (tr (raw (1+ ix) iy))
         (bl (raw ix (1+ iy)))
         (br (raw (1+ ix) (1+ iy)))
         (density (+ (* tl (- 1 dx) (- 1 dy))
                     (* tr dx (- 1 dy))
                     (* bl (- 1 dx) dy)
                     (* br dx dy))))
    (min max-detail
         (floor (* density (+ 1 max-detail))))))

(defun voronoi-nearest-point (x y detail-of)
  "Nearest feature point to (x, y) in cell units.  DETAIL-OF maps a unit
cell (cx cy) to its detail level.  Returns (values min-squared-distance
px py cx cy detail sx sy), the winning site's location and identity."
  (let* ((cell-x (floor x))
         (cell-y (floor y))
         (min-distance most-positive-double-float)
         (best-px 0.0) (best-py 0.0)
         (best-cx 0) (best-cy 0) (best-detail 0) (best-sx 0) (best-sy 0))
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
                (let ((d (voronoi-squared-distance x y px py)))
                  (when (< d min-distance)
                    (setf min-distance d
                          best-px px best-py py
                          best-cx cx best-cy cy
                          best-detail detail
                          best-sx sx best-sy sy)))))))))
    (values min-distance best-px best-py
            best-cx best-cy best-detail best-sx best-sy)))

;; --- Noise functions ------------------------------------------------------

;; Voronoi noise whose cells vary in size, with the sizes mixed together.
;; MAX-DETAIL is the maximum subdivision of a unit cell: each unit cell packs
;; 2^detail feature points per axis, so dense cells shrink to 1/2^max-detail
;; their normal size.  DENSITY-SCALE is the wavelength (in unit cells) of the
;; continuous density field that sizes the cells; larger gives smoother,
;; broader transitions between sizes.
(defun generic-voronoi (x y max-detail density-scale)
  (setf x (/ x *size*))
  (setf y (/ y *size*))
  (let ((d (voronoi-nearest-point
            x y
            (lambda (cx cy)
              (voronoi-density-detail cx cy max-detail density-scale)))))
    (min 1 (/ (sqrt d) (sqrt 2)))))

(defun voronoi (&optional (detail 0) (density 6))
  (lambda (x y)
    (generic-voronoi x y detail density)))

;; Voronoi noise where every cell contains a spiral.  MAX-DETAIL and
;; DENSITY-SCALE size the cells exactly as in GENERIC-VORONOI.  The spiral is
;; centered on each cell's feature point and cut off at the cell boundary.
;; TURNS and CONTRAST may each be a noise function (x y) -> value, or a
;; constant; the noise result is used directly (no scaling or offset).  TURNS
;; is the number of spiral revolutions per unit radius; CONTRAST scales the
;; spiral amplitude around the 0.5 mid-point (1 = full swing, 0 = flat).
(defun generic-voronoi-spiral (x y max-detail density-scale turns contrast)
  (let ((contrast-value (if (functionp contrast)
                            (funcall contrast x y)
                            contrast))
        (turns-value (if (functionp turns)
                         (funcall turns x y)
                         turns)))
    (setf x (/ x *size*))
    (setf y (/ y *size*))
    (multiple-value-bind (min-distance px py cx cy detail sx sy)
        (voronoi-nearest-point
         x y
         (lambda (cx cy)
           (voronoi-density-detail cx cy max-detail density-scale)))
      (declare (ignore min-distance))
      (let* ((dx (- x px))
             (dy (- y py))
             (radius (sqrt (+ (* dx dx) (* dy dy))))
             (theta (atan dy dx))
             (phase (* 2 pi
                       (with-seed-offset (37)
                         (raw (+ cx (* 4093 sx) (* 10007 detail))
                              (+ cy (* 8191 sy) (* 10009 detail)))))))
        (+ 0.5 (* 0.5 contrast-value (sin (+ theta phase (* 2 pi turns-value radius)))))))))

(defun voronoi-spiral (&key (detail 2) (density 6) (turns 3) (contrast #'perlin))
  (lambda (x y)
    (generic-voronoi-spiral x y detail density turns contrast)))
