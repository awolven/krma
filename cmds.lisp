(in-package :krma)

(eval-when (:compile-toplevel :load-toplevel)
  (when krma::*debug*
    (declaim (optimize (safety 3) (debug 3))))
  (unless krma::*debug*
    (declaim (optimize (speed 3) (safety 0) (debug 0)))
    (declaim (inline %resinstance-cmd-1))))

(defstruct (essential-draw-indexed-cmd
            (:conc-name "CMD-")
            (:constructor make-essential-draw-indexed-cmd (draw-list first-idx elem-count vtx-offset)))
  (first-idx 0 :type (unsigned-byte 32))
  (elem-count 0 :type (unsigned-byte 32))
  (vtx-offset 0 :type (unsigned-byte 32))
  (draw-list nil)
  (deleted? nil))
  

(defmethod print-object ((object essential-draw-indexed-cmd) stream)
  (print-unreadable-object (object stream :type t :identity t)
    (princ "first-idx: " stream)
    (princ (cmd-first-idx object) stream)
    (princ " elem-count: " stream)
    (princ (cmd-elem-count object) stream)
    (princ " vtx-offset: " stream)
    (princ (cmd-vtx-offset object) stream))
  object)

(defstruct (standard-draw-indexed-cmd
            (:include essential-draw-indexed-cmd)
            (:conc-name "CMD-")
            (:constructor make-standard-draw-indexed-cmd
                (draw-list first-idx elem-count vtx-offset
                 &optional (handle nil) (group nil) (model-mtx nil) (color-override nil) (texture *white-texture*)
		   (point-size nil) (line-thickness nil) (material *default-material*)
		   (elevation 0) (instance-array nil))))
  (group)
  (model-mtx)
  (color-override)
  (texture)
  (point-size)
  (line-thickness)
  (material)
  (elevation)
  (instance-array)
  (handle))

(defstruct (text-draw-indexed-cmd
	     (:include standard-draw-indexed-cmd)
	     (:conc-name "TEXT-CMD-")
	     (:constructor make-text-draw-indexed-cmd
			   (font draw-list first-idx elem-count vtx-offset
			    &optional
			      (handle nil)
			      (group nil)
			      (model-mtx nil)
			      (color-override nil)
			      (texture *white-texture*)
			      (point-size nil)
			      (line-thickness nil)
			      (material nil)
			      (elevation 0)
			      (instance-array nil))))
  (font))

(defstruct (field-draw-indexed-cmd
            (:include standard-draw-indexed-cmd)
            (:conc-name "FIELD-CMD-")
            (:constructor make-field-draw-indexed-cmd
                (field-data
                 draw-list first-idx elem-count vtx-offset
                 &optional
		   (handle nil)
                   (group nil)
                   (model-mtx nil)
                   (color-override nil)
                   (texture *white-texture*)
                   (point-size nil)
                   (line-thickness nil)
                   (material nil)
                   (elevation 0)
                   (instance-array nil))))
  (field-data nil :type field-data))

