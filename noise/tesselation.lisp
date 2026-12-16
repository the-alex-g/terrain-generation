(load "/home/the-alex-g/projects/terrain-generation/colors.lisp")
(load "/home/the-alex-g/projects/terrain-generation/noise/biomes.lisp")

;; Radius (center to corner) of each hexagon, in world units.
(defparameter *hex-size* 20)

;; Thickness (world units) of the lead lines between hexagons.
(defparameter *lead-width* 1)

;; Lead line color (dark slate).
(defparameter *lead-color* (hex-color #x373c44))

;; Grid deformation: max displacement (world units) and field wavelength
;; (world units).  Set *hex-warp* to 0 to disable.
(defparameter *hex-warp* 3)
(defparameter *hex-warp-scale* 60)

;; Wavelength (world units) of the straight-vs-curved mask field.
(defparameter *hex-warp-mask-scale* 80)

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

(defun warp-fbm (x y)
  "Multi-octave Perlin value noise in [0,1] for the grid deformation, with a
base wavelength of *hex-warp-scale* and finer octaves for organic detail."
  (let ((f (/ *size* *hex-warp-scale*)))
    (/ (+ (perlin (* x f) (* y f))
          (* 0.5 (perlin (* 2 x f) (* 2 y f)))
          (* 0.25 (perlin (* 4 x f) (* 4 y f)))
          (* 0.125 (perlin (* 8 x f) (* 8 y f))))
       1.875)))

(defun warp-mask (x y)
  "0..1 field deciding how much the grid warps: 0 = straight lines, 1 = curved.
Low frequency, so straight and curved regions are large coherent patches."
  (let* ((f (/ *size* *hex-warp-mask-scale*))
         (v (perlin (* x f) (* y f)))
         (s (max 0.0 (min 1.0 (/ (- v 0.4) 0.2)))))
    (* s s (- 3 (* 2 s)))))

(defun grid-displace (x y)
  "Displace (X Y) by a smooth field, warped only where WARP-MASK is high, so
the grid keeps straight lines in some regions and curves in others."
  (let* ((mag (with-seed-offset (1) (warp-fbm x y)))
         (dir (* pi 2 (with-seed-offset (2) (warp-fbm x y))))
         (amount (* *hex-warp* (warp-mask x y))))
    (values (+ x (* (cos dir) mag amount))
            (+ y (* (sin dir) mag amount)))))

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

;; --- Rectangular BSP tessellation ---

;; Side (world units) of the coarse cell each BSP tree subdivides.
(defparameter *rect-size* 20)

;; Maximum BSP recursion depth (also sets the typical pane size).
(defparameter *rect-depth* 3)

;; Integer resolution of a cell's internal grid (node identity space).
(defparameter *rect-grid* 1024)

(defun node-hash (cx cy x0 y0 x1 y1)
  "Deterministic 0..1 hash of a BSP node's identity.  The six coordinates are
folded into two integers and hashed via RAW so the seed participates (SBCL's
SXHASH ignores list elements past the first few)."
  (raw (+ cx (* 4096 x0) (* 4096 4096 x1))
       (+ cy (* 4096 y0) (* 4096 4096 y1))))

(defun leaf-lead-p (px py x0 y0 x1 y1)
  "True when point (PX PY), in grid units, is within *lead-width* of the
rectangle [x0 x1]x[y0 y1]'s edges."
  (let ((d (min (- px x0) (- x1 px) (- py y0) (- y1 py))))
    (< d (/ (* *lead-width* *rect-grid*) (* 2 *rect-size*)))))

(defun rect-bsp (x y)
  "Flat color of the BSP rectangle containing (X Y): a non-grid-aligned
rectangular tessellation with lead lines on the split edges."
  (let* ((sx (/ x *rect-size*))
         (sy (/ y *rect-size*))
         (cx (floor sx))
         (cy (floor sy))
         (px (* (- sx cx) *rect-grid*))
         (py (* (- sy cy) *rect-grid*)))
    (labels ((leaf-p (x0 y0 x1 y1 depth)
               (or (>= depth *rect-depth*)
                   (< (- x1 x0) 4)
                   (< (- y1 y0) 4)
                   (< (with-seed-offset (1) (node-hash cx cy x0 y0 x1 y1))
                      (/ depth *rect-depth*))))
             (descend (x0 y0 x1 y1 depth)
               (if (leaf-p x0 y0 x1 y1 depth)
                   (let ((idx (mod (floor (* (with-seed-offset (4) (node-hash cx cy x0 y0 x1 y1))
                                             (length *biome-spec*)))
                                    (length *biome-spec*))))
                     (if (leaf-lead-p px py x0 y0 x1 y1)
                         *lead-color*
                         (entry-color (nth idx *biome-spec*))))
                   (if (> (with-seed-offset (2) (node-hash cx cy x0 y0 x1 y1)) 0.5)
                       (let* ((f (max 0.2 (min 0.8 (with-seed-offset (3) (node-hash cx cy x0 y0 x1 y1)))))
                              (m (max (1+ x0) (min (1- x1) (+ x0 (floor (* f (- x1 x0))))))))
                         (if (< px m)
                             (descend x0 y0 m y1 (1+ depth))
                             (descend m y0 x1 y1 (1+ depth))))
                       (let* ((f (max 0.2 (min 0.8 (with-seed-offset (3) (node-hash cx cy x0 y0 x1 y1)))))
                              (m (max (1+ y0) (min (1- y1) (+ y0 (floor (* f (- y1 y0))))))))
                         (if (< py m)
                             (descend x0 y0 x1 m (1+ depth))
                             (descend x0 m x1 y1 (1+ depth))))))))
      (descend 0 0 *rect-grid* *rect-grid* 0))))

;; --- Circles over the rectangles ---

;; Circle pane spacing (world units); defaults to *hex-size*.
(defparameter *circle-distance* *hex-size*)

;; Maximum circle radius (world units); defaults to *hex-size*/4.
(defparameter *circle-radius* (/ *hex-size* 4))

(defun nearest-circle (x y)
  "Find the nearest circle center to (X Y).  Returns (values distance cx cy):
the distance in world units and the center's cell.  Centers sit one per cell of
spacing *circle-distance*, with limited jitter so circles never overlap."
  (let* ((sx (/ x *circle-distance*))
         (sy (/ y *circle-distance*))
         (cx (floor sx))
         (cy (floor sy))
         (best most-positive-double-float)
         (best-cx 0) (best-cy 0))
    (loop for oy from -1 to 1 do
      (loop for ox from -1 to 1 do
        (let* ((ccx (+ cx ox))
               (ccy (+ cy oy)))
          (multiple-value-bind (px py) (voronoi-feature-point ccx ccy 0 0 0 0.8)
            (let* ((wx (* px *circle-distance*))
                   (wy (* py *circle-distance*))
                   (d (sqrt (+ (expt (- x wx) 2) (expt (- y wy) 2)))))
              (when (< d best)
                (setf best d best-cx ccx best-cy ccy)))))))
    (values best best-cx best-cy)))

(defun circles (&optional (colors (mapcar #'entry-color *biome-spec*)))
  "Stained-glass tiling: circles (each a pane with its own color) overlaid on
the rectangular BSP grid.  Inside a circle: its color; on the ring: lead;
otherwise: the rectangle underneath."
  (lambda (x y)
    (multiple-value-bind (d cx cy) (nearest-circle x y)
      (let* ((h (min 1.0 (with-seed-offset (5) (raw cx cy))))
             (r (* *circle-radius* (+ 0.2 (* 0.75 h)))))
	(cond ((< d r)
               (let ((idx (mod (floor (* (with-seed-offset (6) (raw cx cy))
					 (length *biome-spec*)))
                               (length *biome-spec*))))
		 (nth idx colors)))
              ((< (abs (- d r)) *lead-width*) *lead-color*)
              (t (rect-bsp x y)))))))

(defun configure-blank-colors ()
  (configure '(#xff0000 #x00ff00 #x0000ff #xff00ff #xffff00 #x00fffff) nil))
