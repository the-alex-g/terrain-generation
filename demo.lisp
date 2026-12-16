(load "main.lisp")
(load "noise/warping.lisp")
(load "noise/spirals.lisp")
(load "noise/tesselation.lisp")

(defmacro show (noise-fn)
  `(progn (print (quote ,noise-fn))
	  (terpri)
	  (sample ,noise-fn)))

(greyscale)
(show (voronoi 2))
(show (scale (voronoi-spiral :turns (remap #'perlin 1.5 3)) 0.5))

; https://www.color-hex.com/color-palette/36578
(configure (list #x5a8b5d #xbec991 #x907350 #x5f8971 #x36563e #x0000ff)
	   (list #'perlin nil (voronoi) (scale (stretch #'perlin 5) 0.5) nil (constant 0.5)))
(show (scale #'perlin 0.5))

(set-biome (circles (mapcar #'hex-color '(#x226666 #x55aaaa #x88bbbb #xbbccdd #x448899))))
(configure '(#xff6f37 #xff8b37 #xffb037 #xffcb37 #xffe737))
(show (constant 1))
