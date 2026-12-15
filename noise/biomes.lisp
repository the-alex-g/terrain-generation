(load "/home/the-alex-g/projects/terrain-generation/noise/noise-base.lisp")
(load "/home/the-alex-g/projects/terrain-generation/noise/voronoi.lisp")

(defparameter *biome-processor* (lambda (x y) (calculate-color 255 255 255)))
(defparameter *biome-size* 8)
(defparameter *default-colors* (mapcar #'hex-color (list #x36563e #x5f8971 #x907350 #xbec991 #x5a8b5d)))

(defun biome-patch-color (colors cx cy)
  "Deterministic random color from COLORS for the patch centered in cell (CX CY)."
  (nth (mod (floor (* (with-seed-offset (13) (raw cx cy)) (length colors)))
            (length colors))
       colors))

(defun get-biome-color (x y)
  (funcall *biome-processor* x y))

(defun set-biomes (biome-fn)
  (setf *biome-processor* biome-fn))

(defun greyscale ()
  (setf *biome-processor* (lambda (x y) '(255 255 255))))

(defun biomes (colors &optional (radius 2) (power 2))
  "Return a noise function (x y) -> (r g b) that tiles COLORS in smooth
patches.  Each unit cell holds one randomly colored patch; nearby patch
colors are blended with a modified-Shepard weight ((radius-d)/(radius*d))^power,
which is pure at a patch center and falls to zero at RADIUS cells out, so
patches stay distinct and boundaries stay seamless."
  (lambda (x y)
    (setf x (/ x *biome-size*))
    (setf y (/ y *biome-size*))
    (let* ((cell-x (floor x))
	   (cell-y (floor y))
	   (extent (ceiling radius))
	   (wr 0.0) (wg 0.0) (wb 0.0)
	   (wsum 0.0))
      (loop for oy from (- extent) to extent do
        (loop for ox from (- extent) to extent do
	  (let* ((cx (+ cell-x ox))
                 (cy (+ cell-y oy)))
	    (multiple-value-bind (px py) (voronoi-feature-point cx cy 0 0 0)
	      (let* ((dx (- x px))
		     (dy (- y py))
		     (d (sqrt (+ (* dx dx) (* dy dy)))))
                (when (< d radius)
		  (let* ((w (expt (/ (- radius d)
				     (* radius (max d 1e-9)))
				  power))
                         (rgb (biome-patch-color colors cx cy)))
		    (incf wr (* w (first rgb)))
		    (incf wg (* w (second rgb)))
		    (incf wb (* w (third rgb)))
		    (incf wsum w))))))))
      (if (zerop wsum)
	  (biome-patch-color colors cell-x cell-y)
	  (list (round (/ wr wsum))
                (round (/ wg wsum))
                (round (/ wb wsum)))))))
