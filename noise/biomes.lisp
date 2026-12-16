(load "/home/the-alex-g/projects/terrain-generation/noise/noise-base.lisp")
(load "/home/the-alex-g/projects/terrain-generation/noise/voronoi.lisp")

(defparameter *breadth* 2)
;; Fallback elevation (0..1) for biome patches without their own function.
(defparameter *default-elevation-processor*
  (lambda (x y)
    (* 0.25
       (1+ (sin (* x (/ 1 *breadth*))))
       (1+ (cos (* y (/ 1 *breadth*)))))))

;; Biome spec: (color . elevation-fn) pairs; bare colors fall back to
;; *default-elevation-processor*.  Elevation functions return 0..1.
(defparameter *biome-spec*
  (list (cons (calculate-color 220 60 60) (constant 0.8))  ; highlands
        (cons (calculate-color 80 160 80) (constant 0.3))  ; lowlands
        (calculate-color 60 100 200)))                         ; fallback

(defparameter *biome-size* 20)
(defparameter *biome-color-accessor* (constant '(255 255 255)))

(defun greyscale ()
  (setf *biome-spec* '((255 255 255))))

(defun configure (colors &optional fns)
  (setf *biome-spec*
	(let ((p-colors (mapcar (lambda (color)
				  (if (integerp color)
				      (hex-color color)
				      color))
				colors)))
	  (if fns
	      (mapcar (lambda (color fn)
			(if fn
			    (cons color fn)
			    color))
		      p-colors fns)
	      p-colors))))

(defun patch-index (cx cy)
  "Deterministic index into *BIOME-SPEC* for the patch centered in cell (CX CY).
Shared by BIOMES and ELEVATIONS so a patch's color and elevation always come
from the same entry."
  (mod (floor (* (with-seed-offset (13) (raw cx cy)) (length *biome-spec*)))
       (length *biome-spec*)))

(defun entry-color (entry)
  "The color part of a *BIOME-SPEC* entry, which is either (color . fn) or a bare color."
  (if (consp (car entry)) (car entry) entry))

(defun entry-elevation-fn (entry default-fn)
  "The elevation function of a *BIOME-SPEC* entry, or DEFAULT-FN when the entry is a
bare color or has no function.  COERCE accepts a function object, a symbol,
or a quoted lambda expression."
  (coerce (or (and (consp (car entry)) (cdr entry)) default-fn)
          'function))

(defun patch-samples (x y extractor radius power)
  "Gather weighted samples around (X Y), in cell units.  EXTRACTOR maps a cell
(cx cy) to the value to blend for that patch.  Returns (values weights values),
two parallel lists, each weighted by the modified-Shepard falloff."
  (let* ((cell-x (floor x))
         (cell-y (floor y))
         (extent (ceiling radius))
         (weights nil)
         (values nil))
    (loop for oy from (- extent) to extent do
      (loop for ox from (- extent) to extent do
        (let* ((cx (+ cell-x ox))
               (cy (+ cell-y oy)))
          (multiple-value-bind (px py) (voronoi-feature-point cx cy 0 0 0)
            (let* ((dx (- x px))
                   (dy (- y py))
                   (d (sqrt (+ (* dx dx) (* dy dy)))))
              (when (< d radius)
                (push (expt (/ (- radius d)
                               (* radius (max d 1e-9)))
                            power)
                      weights)
                (push (funcall extractor cx cy) values)))))))
    (values (nreverse weights) (nreverse values))))

(defun biomes (x y &optional (radius 2) (power 2))
  "Return a noise function (x y) -> (r g b) that tiles the colors of *BIOME-SPEC* in
smooth patches.  *BIOME-SPEC* is a list of entries: (color . elevation-fn), or a bare
color (which uses the global elevation processor in ELEVATIONS)."
  (setf x (/ x *biome-size*))
  (setf y (/ y *biome-size*))
  (multiple-value-bind (weights values)
      (patch-samples x y
                     (lambda (cx cy)
                       (entry-color (nth (patch-index cx cy) *biome-spec*)))
                     radius power)
    (let ((wr 0.0) (wg 0.0) (wb 0.0) (wsum 0.0))
      (loop for w in weights for rgb in values do
        (incf wr (* w (first rgb)))
        (incf wg (* w (second rgb)))
        (incf wb (* w (third rgb)))
        (incf wsum w))
      (if (zerop wsum)
          (entry-color (nth (patch-index (floor x) (floor y)) *biome-spec*))
          (list (round (/ wr wsum))
                (round (/ wg wsum))
                (round (/ wb wsum)))))))

(defun sharp-biomes (x y)
  "Nearest-patch color at (X Y) with sharp Voronoi boundaries (no blending)."
  (setf x (/ x *biome-size*))
  (setf y (/ y *biome-size*))
  (multiple-value-bind (min-distance px py cx cy)
      (voronoi-nearest-point x y (constant 0))
    (declare (ignore min-distance px py))
    (entry-color (nth (patch-index cx cy) *biome-spec*))))

(defun elevations (x y &optional (radius 2) (power 2))
  "Return a noise function (x y) -> height that blends the elevation functions
of *BIOME-SPEC* in smooth patches.  Each patch's function is called with world
coordinates; entries without a function fall back to DEFAULT-FN (by default the
value of *elevation-processor* captured at call time)."
  (let ((wx x) (wy y))
    (setf x (/ x *biome-size*))
    (setf y (/ y *biome-size*))
    (multiple-value-bind (weights values)
        (patch-samples x y
                       (lambda (cx cy)
                         (funcall (entry-elevation-fn
                                   (nth (patch-index cx cy) *biome-spec*)
                                   *default-elevation-processor*)
                                  wx wy))
                       radius power)
      (let ((sum 0.0) (wsum 0.0))
        (loop for w in weights for h in values do
          (incf sum (* w h))
          (incf wsum w))
        (if (zerop wsum)
            (funcall (entry-elevation-fn
                      (nth (patch-index (floor x) (floor y)) *biome-spec*)
                      *default-elevation-processor*)
                     wx wy)
            (/ sum wsum))))))

(defun get-biome-color (x y)
  (funcall *biome-color-accessor* x y))

(defun set-elevation-processor (func)
  (setf *default-elevation-processor* func))

(defun get-elevation-percent (pos)
  (elevations (x pos) (y pos)))

(defun set-biome (fn)
  (setf *biome-color-accessor* fn))

(set-biome #'biomes)
