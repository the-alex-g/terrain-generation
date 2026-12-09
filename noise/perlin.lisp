(defun perlin (x y)
  "Generate deterministic 2D Perlin noise in [0, 1]."
  (setf x (/ x *size*))
  (setf y (/ y *size*))

  (labels
      ((gradient (ix iy dx dy)
         (let ((angle (* (raw ix iy)
                         (* 2 pi))))
           (+ (* (cos angle) dx)
              (* (sin angle) dy))))

       (fade (v)
         (* v v v
            (+ (* v (- (* v 6) 15))
               10)))

       (lerp (a b v)
         (+ a (* v (- b a)))))

    (let* ((ix (floor x))
           (iy (floor y))
           (fx (- x ix))
           (fy (- y iy))

           (n00 (gradient ix iy fx fy))
           (n10 (gradient (1+ ix) iy (- fx 1) fy))
           (n01 (gradient ix (1+ iy) fx (- fy 1)))
           (n11 (gradient (1+ ix) (1+ iy)
                          (- fx 1)
                          (- fy 1)))

           (u (fade fx))
           (v (fade fy))

           (nx0 (lerp n00 n10 u))
           (nx1 (lerp n01 n11 u))

           (value (lerp nx0 nx1 v)))
      (max 0
           (min 1
                (+ 0.5
                   (* value 0.7071067811865475)))))))
