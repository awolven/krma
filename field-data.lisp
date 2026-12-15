(in-package :krma)

(defclass field-data (device-memory-owner-mixin)
  ((polynomial-order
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


