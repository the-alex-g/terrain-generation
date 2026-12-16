(load "/home/the-alex-g/projects/terrain-generation/colors.lisp")
(load "/home/the-alex-g/projects/terrain-generation/noise/biomes.lisp")

;; Radius (center to corner) of each hexagon, in world units.
(defparameter *hex-size* 20)

;; Thickness (world units) of the lead lines between hexagons.
(defparameter *lead-width* 2)

;; Lead line color (dark slate).
(defparameter *lead-color* (hex-color #x373c44))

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
with dark lead lines between the panes."
  (multiple-value-bind (q r) (hex-coord x y)
    (if (hex-lead-p x y q r)
        *lead-color*
        (entry-color (nth (hex-index q r) *biome-spec*)))))
