(in-package :krma)

(defmethod field-data-coefficient-memory
    ((field-data field-data))
  (car (field-data-coefficient-memory-cell field-data)))


(defmethod (setf field-data-coefficient-memory)
    (memory-block (field-data field-data))
  (setf (car (field-data-coefficient-memory-cell field-data))
        memory-block))

(defun update-field-data-coefficients (field-data new-coefficients)
  (setf (field-data-coefficient-array field-data)
	new-coefficients)
  (values))

(defun upload-field-coefficient-array
    (device coefficients memory-block size-aligned)

  (let* ((buffer (memory-block-buffer memory-block))
         (memory (allocated-memory buffer))
         (offset (memory-block-offset memory-block))
         (size (* (length coefficients)
                  (foreign-type-size :float))))

    (with-foreign-object (pp-dst :pointer)

      (check-vk-result
       (vkMapMemory (h device)
                    (h memory)
                    offset
                    size-aligned
                    0
                    pp-dst))

      (unwind-protect
           (let ((p-dst (mem-aref pp-dst :pointer)))

             #+sbcl
             (sb-sys:with-pinned-objects (coefficients)
               (vk::memcpy p-dst
                           (sb-sys:vector-sap coefficients)
                           size))

             #-sbcl
             (loop for coefficient across coefficients
                   for i from 0
                   do (setf (mem-aref p-dst :float i)
                            coefficient))

             (with-foreign-object
                 (p-range '(:struct VkMappedMemoryRange))

               (zero-struct p-range
                            '(:struct VkMappedMemoryRange))

               (with-foreign-slots
                   ((%vk::sType
                     %vk::memory
                     %vk::size
                     %vk::offset)
                    p-range (:struct VkMappedMemoryRange))

                 (setf %vk::sType
                       VK_STRUCTURE_TYPE_MAPPED_MEMORY_RANGE
                       %vk::memory (h memory)
                       %vk::size size-aligned
                       %vk::offset offset))

               (check-vk-result
                (vkFlushMappedMemoryRanges
                 (h device) 1 p-range))))

        (vkUnmapMemory (h device) (h memory)))))

  (values))

(defun ensure-field-data-reclamation-state (dpy field-data)
  (let ((state (display-reclamation-state dpy))
        (old-state (field-data-reclamation-state field-data)))

    (cond
      ((null old-state)
       (register-deferred-memory-finalizer
        field-data
        (field-data-coefficient-memory-cell field-data)
        state)
       (setf (field-data-reclamation-state field-data) state))

      ((not (eq old-state state))
       (error "FIELD-DATA belongs to a different reclamation state.")))

    state))

(defun maybe-initialize-field-data-buffer (dpy field-data)

  (let ((device (default-logical-device dpy))
        (state (ensure-field-data-reclamation-state dpy field-data))
        (coefficients (field-data-coefficient-array field-data)))

    (unless (and
             (eq coefficients
                 (field-data-uploaded-coefficient-array field-data))
             (field-data-coefficient-memory field-data))

      (let* ((size (* (length coefficients)
                      (foreign-type-size :float)))
             (size-aligned (aligned-size size))
             (old-memory
               (field-data-coefficient-memory field-data))
             (new-memory nil))

        (assert (plusp size))

        (unwind-protect
             (progn
               (setf new-memory
                     (acquire-memory-sized
                      device
                      size-aligned
                      VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT))

               (upload-field-coefficient-array
                device coefficients new-memory size-aligned)

               (setf (field-data-coefficient-memory field-data)
                     new-memory
                     (field-data-coefficient-size-aligned field-data)
                     size-aligned
                     (field-data-uploaded-coefficient-array field-data)
                     coefficients)

               (setf new-memory nil))

          (when new-memory
            (release-memory new-memory)))

        (when old-memory
          (defer-release-memory-1 state old-memory)))))

  (values))

(defun make-test-field-color-map (display)
  (let* ((device (default-logical-device display))
         (descriptor-pool (default-descriptor-pool device))
         (sampler (krma-texture-sampler display))
         (texture-dsl
           (krma-texture-descriptor-set-layout display))
         (width 256)
         (bitmap
           (make-array (* width 4)
                       :element-type '(unsigned-byte 8))))

    (dotimes (i width)
      (let* ((s (/ i 255.0f0))
             (r (max 0.0f0 (- (* 2.0f0 s) 1.0f0)))
             (g (- 1.0f0 (abs (- (* 2.0f0 s) 1.0f0))))
             (b (max 0.0f0 (- 1.0f0 (* 2.0f0 s))))
             (offset (* i 4)))

        ;; Match the existing bitmap channel ordering.
        (setf (aref bitmap offset)       (round (* b 255))
              (aref bitmap (+ offset 1)) (round (* g 255))
              (aref bitmap (+ offset 2)) (round (* r 255))
              (aref bitmap (+ offset 3)) 255)))

    (vk::with-command-pool (command-pool device)
      (make-vulkan-texture
       device sampler texture-dsl descriptor-pool
       command-pool 4 bitmap width 1))))


