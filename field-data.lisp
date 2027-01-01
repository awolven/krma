(in-package :krma)

(defclass field-data (device-memory-owner-mixin)
  ((array
    :type (or null (simple-array single-float (*))))

   (polynomial-order
    :initarg :polynomial-order
    :accessor field-data-polynomial-order)

   (minimum
    :initarg :minimum
    :initform 0.0f0
    :accessor field-data-minimum)

   (maximum
    :initarg :maximum
    :initform 1.0f0
    :accessor field-data-maximum)))


(defmethod (setf device-memory-owner-array) :before (array (self field-data))
  (check-type array (simple-array single-float (*))))

(defmethod shared-initialize :before ((instance field-data) slot-names
				      &rest initargs &key array &allow-other-keys)
  (declare (ignore initargs))
  (check-type array (or null (simple-array single-float (*)))))
  
