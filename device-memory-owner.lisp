(in-package :krma)

(defclass device-memory-owner-mixin ()
  ((array
    :initarg :array
    :accessor device-memory-owner-array)

   (uploaded-array
    :initform nil
    :accessor device-memory-owner-uploaded-array)
   
   (memory-cell
    :reader device-memory-owner-cell
    :initform (list nil))

   (reclamation-state
    :accessor device-memory-owner-reclamation-state
    :initform nil)))

(defmethod device-memory ((self device-memory-owner-mixin))
  (car (device-memory-owner-cell self)))

(defun replace-device-memory (state device memory-cell lisp-array size)

  (let ((old-memory (car memory-cell))
        (new-memory nil)
        (size-aligned (aligned-size size)))

    (unless (zerop size)
      (unwind-protect
           (progn
             (setf new-memory
                   (acquire-memory-sized
                    device size-aligned
                    VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT))

             (vk::upload-memory-block
              new-memory lisp-array size size-aligned)

             (setf (car memory-cell) new-memory
                   new-memory nil))

        (when new-memory
          (release-memory new-memory))))

    (when (zerop size)
      (setf (car memory-cell) nil))

    (when old-memory
      (defer-release-memory-1 state old-memory))

    (car memory-cell)))

(defun ensure-device-memory-owner-reclamation-state (dpy self)
  (let ((state (display-reclamation-state dpy))
        (old-state (device-memory-owner-reclamation-state self)))

    (cond
      ((null old-state)
       (register-deferred-memory-finalizer
        self
        (device-memory-owner-cell self)
        state)
       (setf (device-memory-owner-reclamation-state self) state))

      ((not (eq old-state state))
       (error "~S belongs to a different reclamation state." self)))

    state))

(defun ensure-device-memory-owner-memory (dpy self)
  (let ((state (ensure-device-memory-owner-reclamation-state dpy self))
        (array (device-memory-owner-array self)))

    (unless (and (eq array (device-memory-owner-uploaded-array self))
                 (device-memory self))

      (multiple-value-bind (lisp-array size)
          (device-memory-owner-source array)

        (replace-device-memory
         state
         (default-logical-device dpy)
         (device-memory-owner-cell self)
         lisp-array size))

      (setf (device-memory-owner-uploaded-array self) array)))

  (values))

(defgeneric device-memory-owner-source (array))

(defmethod device-memory-owner-source ((array vector))
  (values array
	  (* (length array)
	     (load-time-value (foreign-type-size :float)))))

(defmethod device-memory-owner-source ((array foreign-adjustable-array))
  (values (foreign-array-bytes array)
          (* (foreign-array-fill-pointer array)
             (foreign-array-foreign-type-size array))))

(defun invalidate-device-memory-owner-array (self)
  (setf (device-memory-owner-uploaded-array self) nil)
  (values))
