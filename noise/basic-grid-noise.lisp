(defparameter *seed* 1)
(defparameter *size* 5)

; thanks Chat for pointing out that the thing I needed was just a hashing function
(defun raw (x y)
  (/ (mod (sxhash (cons x y)) 10) 9))

(defun noise (x y)
  (let* ((px (/ x *size*))
	 (py (/ y *size*))
	 (minx (floor px))
	 (maxx (ceiling px))
	 (miny (floor py))
	 (maxy (ceiling py))
	 (dx (- px minx))
	 (dy (- py miny))
	 (tl (raw minx miny))
	 (tr (raw maxx miny))
	 (bl (raw minx maxy))
	 (br (raw maxx maxy)))
    (+ (* tl (- 1 dx) (- 1 dy))
       (* tr dx (- 1 dy))
       (* bl (- 1 dx) dy)
       (* br dx dy))))

(defun get-elevation (pos)
  (round (* *height* (noise (x pos) (y pos)))))
  
