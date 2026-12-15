(defparameter *colors* '((black (0 0 0))
			 (red (255 0 0))
			 (green (0 255 0))
			 (orange (255 165 0))
			 (blue (0 0 255))
			 (purple (128 0 128))
			 (teal (0 128 128))
			 (white (255 255 255))
			 (grey (128 128 128))
			 (dark-red (128 0 0))
			 (light-green (144 238 144))
			 (yellow (255 255 0))
			 (sky-blue (135 206 235))
			 (dark-purple (75 0 130))
			 (dark-teal (0 100 100))))

(defun lerp (a b weight)
  (+ a (* (- b a) weight)))

;; A color is a list of (red green blue), each channel 0..255.
(defun calculate-color (r g b)
  (list r g b))

(defun hex-color (hex)
  "Split an RRGGBB integer HEX code into (red green blue), each 0..255."
  (list (ldb (byte 8 16) hex)
        (ldb (byte 8 8) hex)
        (ldb (byte 8 0) hex)))

(defun darken (color &optional (weight 1/6) (min-percent 0))
  (mapcar (lambda (value)
	    (round (lerp value (* min-percent value) weight)))
	  color))

#|
(labels ((color-name (color number)
	   (read-from-string (format nil "~a-~d" color number)))
	 (add-color (name number)
	   (push (list name number) *colors*)))
  (loop for x from 1 to 5
	do (add-color (color-name 'red (1- x))
		      (calculate-color x 0 0))
	do (add-color (color-name 'blue (1- x))
		      (calculate-color 0 0 x))
	do (add-color (color-name 'green (1- x))
		      (calculate-color 0 x 0))
	do (add-color (color-name 'purple (1- x))
		      (calculate-color x 0 x))
	do (add-color (color-name 'yellow (1- x))
		      (calculate-color x x 0))
	do (add-color (color-name 'cyan (1- x))
		      (calculate-color 0 x x)))
  (loop for x from 232 to 255
	unless (= x 235) ;; same color as terminal background and color code 0
	  do (add-color (color-name 'grey (- x 232)) x)))
|#

(defun print-colors ()
  (apply-default-colors)
  (loop for r from 0 to 255 by 51
        do (format t "~{~a ~}~%"
                   (loop for g from 0 to 255 by 51
                         collect (format nil "~{~a~^ ~}"
                                         (loop for b from 0 to 255 by 51
                                               collect (apply-color "  "
                                                                    (calculate-color r g b)
                                                                    :bg t)))))))
