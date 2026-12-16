(load "/home/the-alex-g/projects/terrain-generation/colors.lisp")
(load "/home/the-alex-g/projects/terrain-generation/noise/biomes.lisp")

;; Radius (center to corner) of each hexagon, in world units.
(defparameter *hex-size* 20)

;; Thickness (world units) of the lead lines between hexagons.
(defparameter *lead-width* 2)

;; Lead line color (dark slate).
(defparameter *lead-color* (hex-color #x373c44))

;; Grid deformation: max displacement (world units) and field wavelength
;; (world units).  Set *hex-warp* to 0 to disable.
(defparameter *hex-warp* 3)
(defparameter *hex-warp-scale* 60)

(defun hex-coord (x y)
  "Integer axial coordinates (Q R) of the pointy-top hexagon containing (X Y)."
  (let* ((qf (/ (- (* (sqrt 3) x) y) (* 3 *hex-size*)))
         (rf (/ (* 2 y) (* 3 *hex-size*)))
         (xf qf)
         (zf rf)
         (yf (- (- xf) zf))
         (rx (round xf))
         (ry (round yf))
         (rz (round zf))
         (dx (abs (- rx xf)))
         (dy (abs (- ry yf)))
         (dz (abs (- rz zf))))
    (cond ((and (> dx dy) (> dx dz)) (setf rx (- (- ry) rz)))
          ((> dy dz) (setf ry (- (- rx) rz)))
          (t (setf rz (- (- rx) ry))))
    (values rx rz)))

(defun hex-index (q r)
  "Deterministic index into *BIOME-SPEC* for the hexagon at axial (Q R)."
  (mod (floor (* (with-seed-offset (13) (raw q r)) (length *biome-spec*)))
       (length *biome-spec*)))

(defun hex-center (q r)
  "World coordinates of the center of the hexagon at axial (Q R)."
  (values (* *hex-size* (sqrt 3) (+ q (* 0.5 r)))
          (* *hex-size* 1.5 r)))

(defun grid-displace (x y)
  "Displace (X Y) by a smooth low-frequency field to deform the grid."
  (let* ((f (/ *size* *hex-warp-scale*))
         (mag (with-seed-offset (1) (perlin (* x f) (* y f))))
         (dir (* pi 2 (with-seed-offset (2) (perlin (* x f) (* y f))))))
    (values (+ x (* (cos dir) mag *hex-warp*))
            (+ y (* (sin dir) mag *hex-warp*)))))

(defun hex-lead-p (x y q r)
  "True when (X Y) lies within *lead-width* of a hexagon boundary."
  (multiple-value-bind (cx cy) (hex-center q r)
    (let* ((d0 (sqrt (+ (expt (- x cx) 2) (expt (- y cy) 2))))
           (d1 most-positive-double-float))
      (loop for (dq dr) in '((1 0) (-1 0) (0 1) (0 -1) (1 -1) (-1 1))
            do (multiple-value-bind (nx ny) (hex-center (+ q dq) (+ r dr))
                 (setf d1 (min d1
                               (sqrt (+ (expt (- x nx) 2)
                                        (expt (- y ny) 2)))))))
      (< (- d1 d0) *lead-width*))))

(defun hex-honeycomb (x y)
  "Flat color of the hexagon containing (X Y): a stained-glass honeycomb
with dark lead lines between the panes and a slight grid deformation."
  (multiple-value-bind (wx wy) (grid-displace x y)
    (multiple-value-bind (q r) (hex-coord wx wy)
      (if (hex-lead-p wx wy q r)
          *lead-color*
          (entry-color (nth (hex-index q r) *biome-spec*))))))

(defun tri-diag (cx cy)
  "Diagonal orientation of square cell (CX CY): T = \"/\" diagonal (fx=fy),
NIL = \"\\\" diagonal (fx+fy=1)."
  (> (with-seed-offset (19) (raw cx cy)) 0.5))

(defun tri-index (cx cy tri)
  "Deterministic index into *BIOME-SPEC* for triangle TRI (0 or 1) of cell (CX CY)."
  (mod (floor (* (with-seed-offset (17) (raw (+ (* 2 cx) tri) cy))
                 (length *biome-spec*)))
       (length *biome-spec*)))

(defun tri-lead-p (fx fy diag)
  "True when fractional position (FX FY) is within *lead-width* of a triangle edge."
  (let* ((edge (min fx (- 1 fx) fy (- 1 fy)))
         (dd (if diag
                 (/ (abs (- fx fy)) (sqrt 2))
                 (/ (abs (- (+ fx fy) 1)) (sqrt 2))))
         (d (min edge dd)))
    (< (* d *hex-size*) (/ *lead-width* 2))))

(defun triangle-split (x y)
  "Flat color of the triangle containing (X Y): a faceted stained-glass tiling
where each square cell (side *hex-size*) is split along a diagonal, with lead
lines on the edges and the same grid deformation as HEX-HONEYCOMB."
  (multiple-value-bind (wx wy) (grid-displace x y)
    (let* ((sx (/ wx *hex-size*))
           (sy (/ wy *hex-size*))
           (cx (floor sx))
           (cy (floor sy))
           (fx (- sx cx))
           (fy (- sy cy))
           (diag (tri-diag cx cy))
           (tri (if diag
                    (if (>= fx fy) 0 1)
                    (if (< (+ fx fy) 1) 0 1))))
      (if (tri-lead-p fx fy diag)
          *lead-color*
          (entry-color (nth (tri-index cx cy tri) *biome-spec*))))))
