(in-package :krma)

(defstruct (instance-array
	    (:include foreign-adjustable-array)
	    (:constructor make-instance-array
		(&optional
		   (allocated-count +draw-list-alloc-size+)
		   (foreign-type :unsigned-int)
		   (foreign-type-size (foreign-type-size foreign-type))
		   (fill-pointer 0)
		   (bytes (make-array (* (ash foreign-type-size -2)
					 (cl:the fixnum allocated-count))
				      :element-type '(unsigned-byte 32)))))))

(defcstruct 2d-vertex
  (oid :unsigned-int)
  (col :unsigned-int)
  (x :float)
  (y :float))

(defun (setf 2d-vertex-oid) (value bytes offset)
  (declare (type (unsigned-byte 32) value))
  (declare (type (integer 0 #.(ash most-positive-fixnum -9)) offset))
  (declare (type (simple-array (unsigned-byte 32)) bytes))
  (setf (aref bytes (+ (* offset (cl:the (integer 0 512) (load-time-value (ash (foreign-type-size '(:struct 2d-vertex)) -2))))
		       (cl:the fixnum (load-time-value (ash (foreign-slot-offset '(:struct 2d-vertex) 'oid) -2)))))
	value))

(defun (setf 2d-vertex-col) (value bytes offset)
  (declare (type (unsigned-byte 32) value))
  (declare (type (integer 0 #.(ash most-positive-fixnum -9)) offset))
  (declare (type (simple-array (unsigned-byte 32)) bytes))
  (setf (aref bytes (+ (* offset (cl:the (integer 0 512) (load-time-value (ash (foreign-type-size '(:struct 2d-vertex)) -2))))
		       (cl:the fixnum (load-time-value (ash (foreign-slot-offset '(:struct 2d-vertex) 'col) -2)))))
	value))

(defun (setf 2d-vertex-x) (value bytes offset)
  (declare (type single-float value))
  (declare (type (integer 0 #.(ash most-positive-fixnum -9)) offset))
  (declare (type (simple-array (unsigned-byte 32)) bytes))
  (setf (aref bytes (+ (* offset (cl:the (integer 0 512) (load-time-value (ash (foreign-type-size '(:struct 2d-vertex)) -2))))
		       (cl:the fixnum (load-time-value (ash (foreign-slot-offset '(:struct 2d-vertex) 'x) -2)))))
	(float-features:single-float-bits value)))

(defun (setf 2d-vertex-y) (value bytes offset)
  (declare (type single-float value))
  (declare (type (integer 0 #.(ash most-positive-fixnum -9)) offset))
  (declare (type (simple-array (unsigned-byte 32)) bytes))
  (setf (aref bytes (+ (* offset (cl:the (integer 0 512) (load-time-value (ash (foreign-type-size '(:struct 2d-vertex)) -2))))
		       (cl:the fixnum (load-time-value (ash (foreign-slot-offset '(:struct 2d-vertex) 'y) -2)))))
	(float-features:single-float-bits value)))


;; currently the glsl to metal translator has a bug where it will only recognize simple types like vec2, vec3, vec4, float, int etc as a reference type, a struct does not work, so we must make the following fit in a vec4:
(defcstruct 3d-vertex
  (oid :unsigned-int)
  (x :float)
  (y :float)
  (z :float))



(defun (setf 3d-vertex-oid) (value bytes offset)
  (declare (type (unsigned-byte 32) value))
  (declare (type (integer 0 #.(ash most-positive-fixnum -9)) offset))
  (declare (type (simple-array (unsigned-byte 32)) bytes))
  (setf (aref bytes (+ (* offset (cl:the (integer 0 512) (load-time-value (ash (foreign-type-size '(:struct 3d-vertex)) -2))))
		       (cl:the fixnum (load-time-value (ash (foreign-slot-offset '(:struct 3d-vertex) 'oid) -2)))))
	value))


#+NIL
(defun (setf 3d-vertex-col) (value bytes offset)
  (declare (type (unsigned-byte 32) value))
  (declare (type (integer 0 #.(ash most-positive-fixnum -9)) offset))
  (declare (type (simple-array (unsigned-byte 32)) bytes))
  (setf (aref bytes (+ (* offset (cl:the (integer 0 512) (load-time-value (ash (foreign-type-size '(:struct 3d-vertex)) -2))))
		       (cl:the fixnum (load-time-value (ash (foreign-slot-offset '(:struct 3d-vertex) 'col) -2)))))
	value))

(defun (setf 3d-vertex-x) (value bytes offset)
  (declare (type single-float value))
  (declare (type (integer 0 #.(ash most-positive-fixnum -9)) offset))
  (declare (type (simple-array (unsigned-byte 32)) bytes))
  (setf (aref bytes (+ (* offset (cl:the (integer 0 512) (load-time-value (ash (foreign-type-size '(:struct 3d-vertex)) -2))))
		       (cl:the fixnum (load-time-value (ash (foreign-slot-offset '(:struct 3d-vertex) 'x) -2)))))
	(float-features:single-float-bits value)))


(defun (setf 3d-vertex-y) (value bytes offset)
  (declare (type single-float value))
  (declare (type (integer 0 #.(ash most-positive-fixnum -9)) offset))
  (declare (type (simple-array (unsigned-byte 32)) bytes))
  (setf (aref bytes (+ (* offset (cl:the (integer 0 512) (load-time-value (ash (foreign-type-size '(:struct 3d-vertex)) -2))))
		       (cl:the fixnum (load-time-value (ash (foreign-slot-offset '(:struct 3d-vertex) 'y) -2)))))
	(float-features:single-float-bits value)))

(defun (setf 3d-vertex-z) (value bytes offset)
  (declare (type single-float value))
  (declare (type (integer 0 #.(ash most-positive-fixnum -9)) offset))
  (declare (type (simple-array (unsigned-byte 32)) bytes))
  (setf (aref bytes (+ (* offset (cl:the (integer 0 512) (load-time-value (ash (foreign-type-size '(:struct 3d-vertex)) -2))))
		       (cl:the fixnum (load-time-value (ash (foreign-slot-offset '(:struct 3d-vertex) 'z) -2)))))
	(float-features:single-float-bits value)))

(defstruct (2d-vertex-instance-array
            (:include instance-array)
            (:constructor make-2d-vertex-instance-array
		(&optional
		   (allocated-count +draw-list-alloc-size+)
		   (foreign-type '(:struct 2d-vertex))
		   (foreign-type-size (foreign-type-size foreign-type))
		   (fill-pointer 0)
		   (bytes (make-array (* (cl:the (integer 0 #.(ash most-positive-fixnum -9)) allocated-count)  (ash (cl:the (integer 0 512) foreign-type-size) -2)) :element-type '(unsigned-byte 32)))))))

(defun 2d-vertex-instance-array-push-extend (2d-vertex-instance-array ub32-oid sf-x sf-y ub32-color)
  "Function for adding 2d-vertex to a 2d-vertex-instance-array."
  (declare (type 2d-vertex-instance-array 2d-vertex-instance-array))
  (declare (type single-float sf-x sf-y))
  (declare (type (unsigned-byte 32) ub32-oid ub32-color))
  (let ((vertex-type-size-uint (load-time-value (ash (foreign-type-size '(:struct 2d-vertex)) -2)))
	(vertex-type-size (load-time-value (foreign-type-size '(:struct 2d-vertex)))))
    (declare (type (integer 0 512) vertex-type-size-uint vertex-type-size))
    (with-slots (bytes fill-pointer allocated-count) 2d-vertex-instance-array
      (let ((fp fill-pointer)
	    (alloc-count allocated-count))
	(declare (type fixnum fp))
	(declare (type (integer 0 #.(ash most-positive-fixnum -10)) alloc-count))
	(unless (< fp alloc-count)
	  (let ((new-count (* 2 alloc-count)))
	    (declare (type fixnum new-count))
	    (let ((new-array (make-array (* new-count vertex-type-size-uint) :element-type '(unsigned-byte 32)))
		  (old-array bytes))
	      #+SBCL(sb-sys:with-pinned-objects (new-array old-array)
		(memcpy (sb-sys:vector-sap new-array)
			(sb-sys:vector-sap old-array)
			(* (cl:the (integer 0 #.(ash most-positive-fixnum -9)) fill-pointer)
			   (cl:the (integer 0 512) vertex-type-size))))

	      #+ALLEGRO
	      (loop for i from 0 below (* fill-pointer vertex-type-size-uint)
		    do (setf (aref new-array i) (aref old-array i)))
	      
	      #+CCL
	      (ccl::%copy-ivector-to-ivector old-array 0 new-array 0
					     (* (cl:the (integer 0 #.(ash most-positive-fixnum -9)) fill-pointer)
						(cl:the (integer 0 512) vertex-type-size)))
	      (setf bytes new-array)
	      (setf allocated-count new-count))))
	;; setf foreign-slot-value has got to be slow
	;; especially when it can't reason about the type at compile time.
	(setf (2d-vertex-oid bytes fp) ub32-oid
	      (2d-vertex-col bytes fp) ub32-color
	      (2d-vertex-x bytes fp) sf-x
              (2d-vertex-y bytes fp) sf-y)
        (prog1 fp
          (incf fill-pointer))))))

(defstruct (3d-vertex-instance-array
            (:include instance-array)
            (:constructor make-3d-vertex-instance-array
		(&optional
		   (allocated-count +draw-list-alloc-size+)
		   (foreign-type '(:struct 3d-vertex))
		   (foreign-type-size (foreign-type-size foreign-type))
		   (fill-pointer 0)
		   (bytes (make-array (* (cl:the (integer 0 #.(ash most-positive-fixnum -9)) allocated-count)  (ash (cl:the (integer 0 512) foreign-type-size) -2)) :element-type '(unsigned-byte 32)))))))

(defun 3d-vertex-instance-array-push-extend (3d-vertex-instance-array ub32-oid sf-x sf-y sf-z)
  "Function for adding 3d-vertex to a 3d-vertex-instance-array."
  (declare (type 3d-vertex-instance-array 3d-vertex-instance-array))
  (declare (type single-float sf-x sf-y sf-z))
  (declare (type (unsigned-byte 32) ub32-oid))
  (let ((vertex-type-size-uint (load-time-value (ash (foreign-type-size '(:struct 3d-vertex)) -2)))
	(vertex-type-size (load-time-value (foreign-type-size '(:struct 3d-vertex)))))
    (declare (type (integer 0 512) vertex-type-size vertex-type-size-uint))
    (with-slots (bytes fill-pointer allocated-count) 3d-vertex-instance-array
      (let ((fp fill-pointer)
	    (alloc-count allocated-count))
	(declare (type fixnum fp))
	(declare (type (integer 0 #.(ash most-positive-fixnum -10)) alloc-count))
	(unless (< fp alloc-count)
	  (let ((new-count (* 2 alloc-count)))
	    (declare (type fixnum new-count))
	    (let ((new-array (make-array (* new-count vertex-type-size-uint) :element-type '(unsigned-byte 32)))
		  (old-array bytes))
	      #+sbcl(sb-sys:with-pinned-objects (new-array old-array)
		(memcpy (sb-sys:vector-sap new-array)
			(sb-sys:vector-sap old-array)
			(* (cl:the (integer 0 #.(ash most-positive-fixnum -9)) fill-pointer)
			   (cl:the (integer 0 512) vertex-type-size))))

	      #+ALLEGRO
	      (loop for i from 0 below (* fill-pointer vertex-type-size-uint)
		    do (setf (aref new-array i) (aref old-array i)))
	      
	      #+CCL
	      (ccl::%copy-ivector-to-ivector old-array 0 new-array 0
					     (* (cl:the (integer 0 #.(ash most-positive-fixnum -9)) fill-pointer)
						(cl:the (integer 0 512) vertex-type-size)))
	      (setf bytes new-array)
	      (setf allocated-count new-count))))
	(setf (3d-vertex-oid bytes fp) ub32-oid
	      ;;(3d-vertex-col bytes fp) ub32-color
	      (3d-vertex-x bytes fp) sf-x
              (3d-vertex-y bytes fp) sf-y
	      (3d-vertex-z bytes fp) sf-z)
        (prog1 fp
          (incf fill-pointer))))))

(defclass instance-list-mixin (device-memory-owner-mixin)
  ())

(defclass polyline-instance-list-mixin (instance-list-mixin)
  ())

(defmethod instance-list-count ((instance-list polyline-instance-list-mixin))
  (1- (foreign-array-fill-pointer (device-memory-owner-array instance-list))))

(defclass 2d-polyline-instance-list (polyline-instance-list-mixin)
  ((array :initform (make-2d-vertex-instance-array))))

(defclass 3d-polyline-instance-list (polyline-instance-list-mixin)
  ((array :initform (make-3d-vertex-instance-array))))



