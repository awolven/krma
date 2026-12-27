(in-package :krma)

(eval-when (:compile-toplevel :load-toplevel)
  (when *muffle-compilation-notes*
    #+sbcl(declaim (sb-ext:muffle-conditions sb-ext:compiler-note))))

(eval-when (:compile-toplevel :load-toplevel)
  (when krma::*debug*
    (declaim (optimize (safety 3) (debug 3))))
  (unless krma::*debug*
    (declaim (optimize (speed 3) (safety 0) (debug 0)))))

(defvar *media* nil)

(defun default-scene ()
  (car *media*))

(defcstruct 3DMatrix
  (m00 :float)
  (m10 :float)
  (m20 :float)
  (m30 :float)

  (m01 :float)
  (m11 :float)
  (m21 :float)
  (m31 :float)

  (m02 :float)
  (m12 :float)
  (m22 :float)
  (m32 :float)

  (m03 :float)
  (m13 :float)
  (m23 :float)
  (m33 :float))

(defun copy-matrix-to-foreign (lisp-matrix p-matrix)
  ;; arrays in 3d-math are column major internally
  ;; matrices in glsl are also column major
  (let ((array (3dm::marr lisp-matrix)))
    (loop for i from 0 below 4
	  do (loop for j from 0 below 4
		   do (setf (mem-aref p-matrix :float (+ j (* i 4)))
			    (clampf (aref array (+ j (* i 4)))))))
    (values)))

(defun copy-float-to-foreign (float p-float)
  ;; arrays in 3d-math are column major internally
  ;; matrices in glsl are also column major
  (setf (mem-aref p-float :float) (clampf float))
  (values))

#+NIL
(defun copy-matrix-to-foreign (lisp-matrix p-matrix)
  (let ((array (3dm.f::marr4 lisp-matrix)))
    (sb-sys:with-pinned-objects (array)
      (vk::memcpy p-matrix (sb-sys:vector-sap array) (load-time-value (* 16 (foreign-type-size :float))))))
  (values))

(defcstruct vertex-uniform-buffer
  (view (:struct 3DMatrix))
  (proj (:struct 3DMatrix))
  (vproj (:struct 3DMatrix))
  (width :float)
  (height :float)
  (near :float)
  (far :float))

(defcstruct fragment-uniform-buffer
  (lights (:array (:struct light) 10))
  (num-lights :unsigned-int)
  (scene-ambient :unsigned-int)
  (pointer-pos-x :float)
  (pointer-pos-y :float)
  (table-pointer :uint64)
  (table-capacity :unsigned-int))
  

(defun update-fragment-uniform-buffer (pipeline scene window current-frame)
  (let ((lights (scene-lights scene)))
    (with-foreign-object (p-stage '(:struct fragment-uniform-buffer))
      (let ((p-lights (foreign-slot-pointer p-stage '(:struct fragment-uniform-buffer) 'lights)))
	(loop  for i from 0 for light in lights
	       when (typep light 'light-mixin)
	       do (let ((p-light (mem-aptr p-lights '(:struct light) i)))
		    (with-slots (position
				 diffuse
				 specular
				 constant-attenuation
				 linear-attenuation
				 quadratic-attenuation
				 spot-cutoff
				 spot-exponent
				 spot-direction)
			light
		      (setf (foreign-slot-value p-light '(:struct light) 'pos-x) (clampf (vx position))
			    (foreign-slot-value p-light '(:struct light) 'pos-y) (clampf (vy position))
			    (foreign-slot-value p-light '(:struct light) 'pos-z) (clampf (vz position))
			    (foreign-slot-value p-light '(:struct light) 'pos-w) (typecase light
										   (directional-light 0.0f0)
										   (light-mixin 1.0f0)
										   (t 0.0f0))
			    (foreign-slot-value p-light '(:struct light) 'diffuse) (canonicalize-color diffuse)
			    (foreign-slot-value p-light '(:struct light) 'specular) (canonicalize-color specular)
			    (foreign-slot-value p-light '(:struct light) 'constant-attenuation) (clampf constant-attenuation)
			    (foreign-slot-value p-light '(:struct light) 'linear-attenuation) (clampf linear-attenuation)
			    (foreign-slot-value p-light '(:struct light) 'quadratic-attenuation) (clampf quadratic-attenuation)
			    (foreign-slot-value p-light '(:struct light) 'spot-cutoff) (clampf spot-cutoff)
			    (foreign-slot-value p-light '(:struct light) 'spot-exponent) (clampf spot-exponent)
			    (foreign-slot-value p-light '(:struct light) 'spot-direction-x) (clampf (vx spot-direction))
			    (foreign-slot-value p-light '(:struct light) 'spot-direction-y) (clampf (vy spot-direction))
			    (foreign-slot-value p-light '(:struct light) 'spot-direction-z) (clampf (vz spot-direction)))))
	       finally (setf (foreign-slot-value p-stage '(:struct fragment-uniform-buffer) 'num-lights) i)
		       (setf (foreign-slot-value p-stage '(:struct fragment-uniform-buffer) 'scene-ambient) (canonicalize-color
													     (scene-ambient scene)))
		       (setf (foreign-slot-value p-stage '(:struct fragment-uniform-buffer) 'table-pointer)
			     (aref (krma-selection-set-table-pointers window) current-frame))
		       (setf (foreign-slot-value p-stage '(:struct fragment-uniform-buffer) 'table-capacity) +select-box-3d-depth+)
		       (multiple-value-bind (x y) (window-cursor-position window)
			 (setf (foreign-slot-value p-stage '(:struct fragment-uniform-buffer) 'pointer-pos-x)
			       (clampf x))

			 ;;(print x)
			 ;;(print y)
			 
			 
			 (setf (foreign-slot-value p-stage '(:struct fragment-uniform-buffer) 'pointer-pos-y)
			       (clampf y)))
			     
			     
	     
		       (copy-uniform-buffer-memory (default-logical-device pipeline)
						   p-stage
						   (allocated-memory (pipeline-fragment-uniform-buffer pipeline))
						   (load-time-value (foreign-type-size '(:struct fragment-uniform-buffer))))))))
  (values))

(defclass krma-essential-scene-mixin ()
  ((im-draw-data :accessor im-draw-data)
   (rm-draw-data :accessor rm-draw-data)
   (lights :initform (list (make-instance 'directional-light)) :accessor scene-lights)
   
   (3d-camera-projection-matrix)
   (3d-camera-view-matrix)
   (2d-camera-projection-matrix)
   (2d-camera-view-matrix)

   (ambient :initform *default-scene-ambient* :accessor scene-ambient)

   (children :initform (fset:set) :accessor node-children))
  (:documentation "Abstract base class for scenes in krma. Define your own scene classes with this mixin as a superclass."))

#+sbcl
(defun finalize-scene (scene)
  (let ((draw-data (im-draw-data scene)))
    (sb-ext:finalize scene
                     #'(lambda ()
                         (%purge-im-groups-1 draw-data))
                     :dont-save t)))

#+(OR ccl ALLEGRO)     
(defun finalize-scene (scene))

(defmethod initialize-instance :after ((instance krma-essential-scene-mixin) &rest initargs &key (display (default-display))
				       &allow-other-keys)
  (declare (ignore initargs))
  (setf (im-draw-data instance) (make-immediate-mode-draw-data "IM Draw Data" display))
  (setf (rm-draw-data instance) (make-array 2 :initial-contents
					    (list
					     (make-retained-mode-draw-data "RM Draw Data 0" display)
					     (make-retained-mode-draw-data "RM Draw Data 1" display))))
  (finalize-scene instance)
  (values))

(defclass standard-scene (krma-essential-scene-mixin)
  ()
  (:documentation "A concrete scene class based on krma-essential-scene-mixin used in tutorial."))


(defgeneric render-scene (scene window viewport dpy command-buffer rm-draw-data im-draw-data releaseme-queue)
  (:documentation "The generic function to render krma scenes. You can define your own methods for your own scene classes and call-next-method if you like."))

(defmethod render-scene ((scene krma-essential-scene-mixin)
			 window viewport dpy command-buffer rm-draw-data im-draw-data releaseme-queue)
  "The default method to render krma scenes."
  (render-3d-scene scene window viewport dpy command-buffer rm-draw-data im-draw-data releaseme-queue)
  (vkCmdNextSubpass (h command-buffer) VK_SUBPASS_CONTENTS_INLINE)
  (render-2d-scene scene window viewport dpy command-buffer rm-draw-data im-draw-data releaseme-queue)
  (values))

(defgeneric render-draw-list-cmds (pipeline draw-data draw-list
				  dpy device command-buffer scene window view proj viewport near far
				  releaseme-queue))

(defgeneric render-2d-scene (scene
			     window viewport dpy command-buffer rm-draw-data im-draw-data releaseme-queue))

(defmethod render-2d-scene ((scene krma-essential-scene-mixin)
			    window viewport dpy command-buffer rm-draw-data im-draw-data
			    releaseme-queue)
  

  ;; todo: think about having separate clos objects for 3d-scene and 2d-scene
  
  (let ((device (default-logical-device dpy))
	(pipeline-store (krma-pipeline-store dpy)))

    (with-slots (x y width height 2d-camera 3d-camera) viewport

      (let ((2d-camera-projection-matrix (camera-proj-matrix 2d-camera))
	    (2d-camera-view-matrix (camera-view-matrix 2d-camera)))    

	(loop for (p dl) on (2d-cmd-oriented-combinations pipeline-store rm-draw-data dpy) by #'cddr
	      do (render-draw-list-cmds p rm-draw-data dl dpy device command-buffer
					scene
					window
					2d-camera-view-matrix 2d-camera-projection-matrix
					viewport 0.0f0 +select-box-2d-depth+
					releaseme-queue))

	(loop for (p dl) on (2d-draw-list-oriented-combinations pipeline-store rm-draw-data dpy) by #'cddr
	      do (render-draw-list p rm-draw-data dl dpy device command-buffer
				   scene
				   window
				   2d-camera-view-matrix 2d-camera-projection-matrix
				   viewport  0.0f0 +select-box-2d-depth+
				   releaseme-queue))

	(loop for (p dl) on (2d-cmd-oriented-combinations pipeline-store im-draw-data dpy) by #'cddr
	      do (render-draw-list-cmds p im-draw-data dl dpy device command-buffer
					scene
					window
					2d-camera-view-matrix 2d-camera-projection-matrix
					viewport 0.0f0 +select-box-2d-depth+
					releaseme-queue))

	(loop for (p dl) on (2d-draw-list-oriented-combinations pipeline-store im-draw-data dpy) by #'cddr
	      do (render-draw-list p im-draw-data dl dpy device command-buffer
				   scene
				   window
				   2d-camera-view-matrix 2d-camera-projection-matrix
				   viewport 0.0f0 +select-box-2d-depth+
				   releaseme-queue))
	(values)))))

(defgeneric render-draw-list (pipeline draw-data draw-list dpy device command-buffer scene window view proj viewport near far releaseme-queue))

(defgeneric render-3d-scene (scene
			    window viewport dpy command-buffer rm-draw-data im-draw-data
			    releaseme-queue))

(defmethod render-3d-scene ((scene krma-essential-scene-mixin)
			    window viewport dpy command-buffer rm-draw-data im-draw-data
			    releaseme-queue)

  ;; todo: think about having separate clos objects for 3d-scene and 2d-scene
  
  (let ((device (default-logical-device dpy))
	(pipeline-store (krma-pipeline-store dpy)))

    (with-slots (x y width height 2d-camera 3d-camera) viewport

      (multiple-value-bind (3d-camera-projection-matrix 3d-camera-view-matrix near far)
	  ;;(bt:with-recursive-lock-held ((slot-value 3d-camera 'adhoc::root-lock))
	    (values (camera-proj-matrix 3d-camera)
		    (camera-view-matrix 3d-camera)
		    (camera-near 3d-camera)
		    (camera-far 3d-camera));;)

	(loop for (p dl) on (3d-draw-list-oriented-combinations pipeline-store rm-draw-data dpy) by #'cddr
	      do (render-draw-list p rm-draw-data dl dpy device command-buffer
				   scene
				   window
				   3d-camera-view-matrix 3d-camera-projection-matrix
				   viewport near far releaseme-queue))

	(loop for (p dl) on (3d-cmd-oriented-combinations pipeline-store rm-draw-data dpy) by #'cddr
	      do (render-draw-list-cmds p rm-draw-data dl dpy device command-buffer
					scene
					window
					3d-camera-view-matrix 3d-camera-projection-matrix
					viewport near far releaseme-queue))

	(loop for (p dl) on (3d-draw-list-oriented-combinations pipeline-store im-draw-data dpy) by #'cddr
	      do (render-draw-list p im-draw-data dl dpy device command-buffer
				   scene
				   window
				   3d-camera-view-matrix 3d-camera-projection-matrix
				   viewport near far releaseme-queue))

	(loop for (p dl) on (3d-cmd-oriented-combinations pipeline-store im-draw-data dpy) by #'cddr
	      do (render-draw-list-cmds p im-draw-data dl dpy device command-buffer
					scene
					window
					3d-camera-view-matrix 3d-camera-projection-matrix
					viewport near far releaseme-queue))	

      (values)))))

;; 2d-point
(defun scene-add-2d-point-primitive (scene group model-matrix point-size color x y &optional (object-id 0) (elevation 0))
  "Retained-mode function, returns a handle for a 2d point primitive.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be an atom, possibly nil (meaning not associated with a group), model-matrix must either be a 3dm:mat4 or nil (nil effectively means identity), point-size should be a positive real number, color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer.  and x and y must be real numbers.  Dispatches actual work to render thread.  To delete the point, you must delete the primitive using the handle or delete the entire group, if any."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type real x y))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (or 3dm.f::mat4 3dm.d::mat4 3dm.rat::mat4 null) model-matrix))
  (declare (type atom group))
  ;; we try to run code which potentially errors outside of render-thread
  ;; the body of rm-dispatch-to-render-thread-with-handle becomes a closure
  (setq color (canonicalize-color color))
  (setq x (clampf x))
  (setq y (clampf y))
  (setq elevation (clampf elevation))
  (setq point-size (clampf point-size))
  (rm-dispatch-to-render-thread-with-handle (scene draw-data handle)
    (%draw-data-add-2d-point-primitive draw-data handle object-id group (when model-matrix (mcopy-mat4-to-single-float model-matrix)) point-size color elevation x y)))

(defun scene-add-2d-point (scene group point-size color x y &optional (object-id 0) (elevation 0))
  "Retained-mode function, returns no values.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be a non-null atom, point-size should be a positive real number, color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer.  and x and y must be real numbers.  Dispatches actual work to render thread.  To delete the point, you must delete the entire group."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type real x y))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (setq color (canonicalize-color color))
  (setq x (clampf x))
  (setq y (clampf y))
  (setq elevation (clampf elevation))
  (setq point-size (clampf point-size))
  (rm-dispatch-to-render-thread (scene draw-data)
    (%draw-data-add-2d-point draw-data object-id group point-size color elevation x y)))

(defun scene-draw-2d-point (scene group point-size color x y &optional (object-id 0) (elevation 0))
  "Immediate-mode function, returns no values.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be a non-null atom, point-size should be a positive real number, color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer.  and x and y must be real numbers.  Performs work in current thread, which should be the render thread.  Effects of this function only last for the current frame."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type real x y point-size))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (setq point-size (clampf point-size))
  (let ((draw-data (im-draw-data scene)))
    (declare (type standard-draw-data draw-data))
    (%draw-data-draw-2d-point draw-data object-id group point-size (canonicalize-color color) (clampf elevation) (clampf x) (clampf y))))

;; 3d-point
(defun scene-add-3d-point-primitive (scene group model-matrix point-size color x y z &optional (object-id 0))
  "Retained-mode function, returns a handle for a 3d point primitive.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be an atom, possibly nil (meaning not associated with a group), model-matrix must either be a 3dm:mat4 or nil (nil effectively means identity), point-size should be a positive real number, color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer, and x, y and z must be real numbers. Dispatches actual work to render thread.  To delete the point, you must delete the primitive using the handle or delete the entire group, if any."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type real x y z point-size))
  (declare (type (or 3dm.f::mat4 3dm.d::mat4 3dm.rat::mat4 null) model-matrix))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type atom group))
  (setq color (canonicalize-color color))
  (setq x (clampf x))
  (setq y (clampf y))
  (setq z (clampf z))
  (setq point-size (clampf point-size))
  (rm-dispatch-to-render-thread-with-handle (scene draw-data handle)
    (%draw-data-add-3d-point-primitive
     draw-data handle object-id group (when model-matrix (mcopy-mat4-to-single-float model-matrix)) point-size color x y z)))

(defun scene-add-3d-point (scene group point-size color x y z &optional (object-id 0))
  "Retained-mode function, adds a point to retained-mode draw-lists, returns no values.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be a non-null atom, point-size should be a positive real number, color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer,  and x and y must be real numbers.  Dispatches actual work to render thread.  To delete the point, you must delete the entire group."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type real x y z point-size))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (setq color (canonicalize-color color))
  (setq x (clampf x))
  (setq y (clampf y))
  (setq z (clampf z))
  (setq point-size (clampf point-size))
  (rm-dispatch-to-render-thread (scene draw-data)
    (%draw-data-add-3d-point draw-data object-id group point-size color x y z)))

(defun scene-draw-3d-point (scene group point-size color x y z &optional (object-id 0))
  "Immediate-mode function, draws a 3d point, returns no values.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be a non-null atom, point-size should be a positive real number, color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer,  and x, y and z must be real numbers.  Performs work in current thread, which should be the render thread."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type real x y z))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (let ((draw-data (im-draw-data scene)))
    (%draw-data-draw-3d-point draw-data object-id group (clampf point-size)
			      (canonicalize-color color) (clampf x) (clampf y) (clampf z))))

;; 2d-line
(defun scene-add-2d-line-primitive (scene group model-matrix line-thickness color x0 y0 x1 y1 &optional (object-id 0) (elevation 0))
  "Retained-mode function, returns a handle for a 2d line primitive.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be an atom, possibly nil (meaning not associated with a group), model-matrix must either be a 3dm:mat4 or nil (nil effectively means identity), line-thickness should be a positive real number, color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer.  x0, y0 and x1, y1  must be real numbers which represent the endpoints of the line.  Dispatches actual work to render thread.  To delete the line segment, you must delete the primitive using the handle."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type real x0 y0 x1 y1 line-thickness))
  (declare (type (or 3dm.f::mat4 3dm.d::mat4 3dm.rat::mat4 null) model-matrix))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type atom group))
  (setq color (canonicalize-color color))
  (setq x0 (clampf x0))
  (setq y0 (clampf y0))
  (setq x1 (clampf x1))
  (setq y1 (clampf y1))
  (setq elevation (clampf elevation))
  (setq line-thickness (clampf line-thickness))
  (rm-dispatch-to-render-thread-with-handle (scene draw-data handle)
    (%draw-data-add-2d-line-primitive
     draw-data handle object-id group (when model-matrix (mcopy-mat4-to-single-float model-matrix)) line-thickness color elevation x0 y0 x1 y1)))

(defun scene-add-2d-line (scene group line-thickness color x0 y0 x1 y1 &optional (object-id 0) (elevation 0))
  "Retained-mode function, adds a 2d line segment to draw lists.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be a non-null atom,  line-thickness should be a positive real number, color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer.  x0, y0 and x1, y1  must be real numbers which represent the endpoints of the line.  Dispatches actual work to render thread.  To delete the line segment, you must delete the entire group."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type real x0 y0 x1 y1 line-thickness))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (setq color (canonicalize-color color))
  (setq x0 (clampf x0))
  (setq y0 (clampf y0))
  (setq x1 (clampf x1))
  (setq y1 (clampf y1))
  (setq line-thickness (clampf line-thickness))
  (setq elevation (clampf elevation))
  (rm-dispatch-to-render-thread (scene draw-data)
    (%draw-data-add-2d-line draw-data object-id group line-thickness color elevation x0 y0 x1 y1)))

(defun scene-draw-2d-line (scene group line-thickness color x0 y0 x1 y1 &optional (object-id 0) (elevation 0))
  "Immediate-mode function, draws a 2d line segment.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be a non-null atom, line-thickness should be a positive real number, color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer.  x0, y0 and x1, y1  must be real numbers which represent the endpoints of the line.  Performs work in current thread, which should be the render thread.  Effects of this function only last for the current frame."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type real x0 y0 x1 y1 line-thickness))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (let ((draw-data (im-draw-data scene)))
    (%draw-data-draw-2d-line draw-data object-id group (clampf line-thickness)
			     (canonicalize-color color) (clampf elevation) (clampf x0) (clampf y0) (clampf x1) (clampf y1))))

;; 3d-line
(defun scene-add-3d-line-primitive (scene group model-matrix line-thickness color x0 y0 z0 x1 y1 z1 &optional (object-id 0))
  "Retained-mode function, returns a handle for a 3d line primitive.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be an atom, possibly nil (meaning not associated with a group), model-matrix must either be a 3dm:mat4 or nil (nil effectively means identity), line-thickness should be a positive real number, color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer.  x0, y0, z0 and x1, y1, z1  must be real numbers which represent the endpoints of the line.  Dispatches actual work to render thread.  To delete the line segment, you must delete the primitive using the handle or delete the entire group, if any."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type real x0 y0 z0 x1 y1 z1 line-thickness))
  (declare (type (or 3dm.f::mat4 3dm.d::mat4 3dm.rat::mat4 null) model-matrix))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type atom group))
  (setq color (canonicalize-color color))
  (setq x0 (clampf x0))
  (setq y0 (clampf y0))
  (setq z0 (clampf z0))
  (setq x1 (clampf x1))
  (setq y1 (clampf y1))
  (setq z1 (clampf z1))
  (setq line-thickness (clampf line-thickness))
  (rm-dispatch-to-render-thread-with-handle (scene draw-data handle)
    (%draw-data-add-3d-line-primitive draw-data handle object-id group (when model-matrix (mcopy-mat4-to-single-float model-matrix)) line-thickness color x0 y0 z0 x1 y1 z1)))

(defun scene-add-3d-line (scene group line-thickness color x0 y0 z0 x1 y1 z1 &optional (object-id 0))
  "Retained-mode function, adds a 3d line segment to the draw lists.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be a non-null atom,  line-thickness should be a positive real number, color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer.  x0, y0, z0 and x1, y1, z1  must be real numbers which represent the endpoints of the line.  Dispatches actual work to render thread.  To delete the line you must delete the entire group."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type real x0 y0 z0 x1 y1 z1 line-thickness))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (setq color (canonicalize-color color))
  (setq x0 (clampf x0))
  (setq y0 (clampf y0))
  (setq z0 (clampf z0))
  (setq x1 (clampf x1))
  (setq y1 (clampf y1))
  (setq z1 (clampf z1))
  (setq line-thickness (clampf line-thickness))
  (rm-dispatch-to-render-thread (scene draw-data)
    (%draw-data-add-3d-line draw-data object-id group line-thickness color x0 y0 z0 x1 y1 z1)))

(defun scene-draw-3d-line (scene group line-thickness color x0 y0 z0 x1 y1 z1 &optional (object-id 0))
  "Retained-mode function, adds a 3d line segment to the draw lists.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be a non-null atom,  line-thickness should be a positive real number, color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer.  x0, y0, z0 and x1, y1, z1  must be real numbers which represent the endpoints of the line.  Dispatches actual work to render thread.  To delete the line you must delete the entire group."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type real x0 y0 x0 x1 y1 z1 line-thickness))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (let ((draw-data (im-draw-data scene)))
    (%draw-data-draw-3d-line draw-data object-id group (clampf line-thickness) (canonicalize-color color)
			     (clampf x0) (clampf y0) (clampf z0)
			     (clampf x1) (clampf y1) (clampf z1))))

;; 2d-polyline
(defun scene-add-2d-polyline-primitive (scene group model-matrix closed? line-thickness color vertices &optional (object-id 0) (elevation 0))
  "Retained-mode function, returns a handle for a 2d polyline primitive.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be an atom, possibly nil (meaning not associated with a group), model-matrix must either be a 3dm:mat4 or nil (nil effectively means identity), closed? should be a boolean, which specifies whether to draw a segment between the last vertex and the first vertex, line-thickness should be a positive real number, color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer.  vertices should be of the form (list x0 y0 x1 y1 ... xn yn) where the x's and the y's are vertex points of the polyline and must be real numbers.   Dispatches actual work to render thread.  To delete the polyline, you must delete the primitive using the handle or delete the entire group, if any."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type real line-thickness))
  (declare (type boolean closed?))
  (declare (type sequence vertices))
  (declare (type (or 3dm.f::mat4 3dm.d::mat4 3dm.rat::mat4 null) model-matrix))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type atom group))
  (setq color (canonicalize-color color))
  (setq line-thickness (clampf line-thickness))
  (setq elevation (clampf elevation))
  (rm-dispatch-to-render-thread-with-handle (scene draw-data handle)
    (%draw-data-add-2d-polyline-primitive
     draw-data handle object-id group (when model-matrix (mcopy-mat4-to-single-float model-matrix)) closed? line-thickness color elevation vertices)))

(defun scene-add-2d-polyline (scene group closed? line-thickness color vertices &optional (object-id 0) (elevation 0))
  "Retained-mode function, adds a 2d polyline to the draw lists.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be a non-null atom,  closed? should be a boolean, which specifies whether to draw a segment between the last vertex and the first vertex, line-thickness should be a positive real number, color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer.  vertices should be of the form (list x0 y0 x1 y1 ... xn yn) where the x's and the y's are vertex points of the polyline and must be real numbers.   Dispatches actual work to render thread.  To delete the polyline, you must delete the entire group."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type real line-thickness))
  (declare (type boolean closed?))
  (declare (type sequence vertices))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (setq color (canonicalize-color color))
  (setq line-thickness (clampf line-thickness))
  (setq elevation (clampf elevation))
  (rm-dispatch-to-render-thread (scene draw-data)
    (%draw-data-add-2d-polyline draw-data object-id group closed? line-thickness color elevation vertices)))

(defun scene-draw-2d-polyline (scene group closed? line-thickness color vertices &optional (object-id 0) (elevation 0))
  "Immediate-mode function, draws a 2d polyline.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be a non-null atom,  closed? should be a boolean, which specifies whether to draw a segment between the last vertex and the first vertex, line-thickness should be a positive real number, color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer.  vertices should be of the form (list x0 y0 x1 y1 ... xn yn) where the x's and the y's are vertex points of the polyline and must be real numbers.   Performs work in current thread, which should be the render thread.  Effects of this function only last for the current frame."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type real line-thickness))
  (declare (type boolean closed?))
  (declare (type sequence vertices))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (let ((draw-data (im-draw-data scene)))
    (%draw-data-draw-2d-polyline
     draw-data object-id group closed? (clampf line-thickness) (canonicalize-color color) (clampf elevation) vertices)))

;; 2d-triangle
(defun scene-add-2d-triangle-primitive (scene group model-matrix line-thickness color x0 y0 x1 y1 x2 y2 &optional (object-id 0) (elevation 0))
  "Retained-mode function, returns a handle for a 2d triangle outline primitive.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be an atom, possibly nil (meaning not associated with a group), model-matrix must either be a 3dm:mat4 or nil (nil effectively means identity),  line-thickness should be a positive real number, color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer.  x0, y0, x1, y1, x2 and y2 are the three vertex coordinates of the triangle and must be real numbers.   Dispatches actual work to render thread.  To delete the triangle, you must delete the primitive using the handle or delete the entire group, if any."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type real x0 y0 x1 y1 x2 y2 line-thickness))
  (declare (type (or 3dm.f::mat4 3dm.d::mat4 3dm.rat::mat4 null) model-matrix))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type atom group))
  (setq color (canonicalize-color color))
  (setq x0 (clampf x0))
  (setq y0 (clampf y0))
  (setq x1 (clampf x1))
  (setq y1 (clampf y1))
  (setq x2 (clampf x2))
  (setq y2 (clampf y2))
  (setq line-thickness (clampf line-thickness))
  (setq elevation (clampf elevation))
  (rm-dispatch-to-render-thread-with-handle (scene draw-data handle)
    (%draw-data-add-2d-polyline-primitive draw-data handle object-id group
					  (when model-matrix (mcopy-mat4-to-single-float model-matrix)) t line-thickness color elevation
					  (list x0 y0 x1 y1 x2 y2))))

(defun scene-add-2d-triangle (scene group line-thickness color x0 y0 x1 y1 x2 y2 &optional (object-id 0) (elevation 0))
  "Retained-mode function, adds a 2d triangle outline to the draw lists, returns no values.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be an a non-null atom,  line-thickness should be a positive real number, color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer.  x0, y0, x1, y1, x2 and y2 are the three vertex coordinates of the triangle and must be real numbers.   Dispatches actual work to render thread.  To delete the triangle, you must delete the entire group."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type real x0 y0 x1 y1 x2 y2 line-thickness))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (setq color (canonicalize-color color))
  (setq x0 (clampf x0))
  (setq y0 (clampf y0))
  (setq x1 (clampf x1))
  (setq y1 (clampf y1))
  (setq x2 (clampf x2))
  (setq y2 (clampf y2))
  (setq line-thickness (clampf line-thickness))
  (setq elevation (clampf elevation))
  (rm-dispatch-to-render-thread (scene draw-data)
    (%draw-data-add-2d-polyline draw-data object-id group t line-thickness color elevation
				(list x0 y0 x1 y1 x2 y2))))

(defun scene-draw-2d-triangle (scene group line-thickness color x0 y0 x1 y1 x2 y2 &optional (object-id 0) (elevation 0))
  "Immediate-mode function, draws a 2d triangle outline, returns no values.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be an a non-null atom,  line-thickness should be a positive real number, color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer.  x0, y0, x1, y1, x2 and y2 are the three vertex coordinates of the triangle and must be real numbers.   Performs work in current thread, which should be the render thread.  Effects of this function only last for the current frame."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type real x0 y0 x1 y1 x2 y2 line-thickness))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (let ((draw-data (im-draw-data scene)))
    (%draw-data-draw-2d-polyline draw-data object-id group t (clampf line-thickness) (canonicalize-color color) (clampf elevation)
				 (list x0 y0 x1 y1 x2 y2))))

;; 2d-rectangle
(defun scene-add-2d-rectangle-primitive (scene group model-matrix line-thickness color x0 y0 x1 y1 &optional (object-id 0) (elevation 0))
  "Retained-mode function, returns a handle for a 2d rectangle outline primitive.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be an atom, possibly nil (meaning not associated with a group), model-matrix must either be a 3dm:mat4 or nil (nil effectively means identity),  line-thickness should be a positive real number, color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer.  x0, y0, x1, and y1 are the top-left and bottom-right corners of the rectangle and must be real numbers.   Dispatches actual work to render thread.  To delete the rectangle, you must delete the primitive using the handle or delete the entire group, if any."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type real x0 y0 x1 y1 line-thickness))
  (declare (type (or 3dm.f::mat4 3dm.d::mat4 3dm.rat::mat4 null) model-matrix))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type atom group))
  (setq color (canonicalize-color color))
  (setq x0 (clampf x0))
  (setq y0 (clampf y0))
  (setq x1 (clampf x1))
  (setq y1 (clampf y1))
  (setq line-thickness (clampf line-thickness))
  (setq elevation (clampf elevation))
  (rm-dispatch-to-render-thread-with-handle (scene draw-data handle)
    (%draw-data-add-2d-polyline-primitive
     draw-data handle object-id group (when model-matrix (mcopy-mat4-to-single-float model-matrix)) t line-thickness color elevation
     (list x0 y0 x0 y1 x1 y1 x1 y0))))


(defun scene-add-2d-rectangle (scene group line-thickness color x0 y0 x1 y1 &optional (object-id 0) (elevation 0))
  "Retained-mode function, adds a 2d rectangle outline to the draw lists, returns no values.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be an a non-null atom,  line-thickness should be a positive real number, color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer.  x0, y0, x1, and y1 are the top-left and bottom-right corners of the rectangle and must be real numbers.   Dispatches actual work to render thread.  To delete the rectangle, you must delete the entire group."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type real x0 y0 x1 y1 line-thickness))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (setq color (canonicalize-color color))
  (setq x0 (clampf x0))
  (setq y0 (clampf y0))
  (setq x1 (clampf x1))
  (setq y1 (clampf y1))
  (setq line-thickness (clampf line-thickness))
  (setq elevation (clampf elevation))
  (rm-dispatch-to-render-thread (scene draw-data)
    (%draw-data-add-2d-polyline draw-data object-id group t line-thickness color elevation
				(list x0 y0 x0 y1 x1 y1 x1 y0))))

(defun scene-draw-2d-rectangle (scene group line-thickness color x0 y0 x1 y1 &optional (object-id 0) (elevation 0))
  "Immediate-mode function, draws a 2d rectangle outline, returns no values.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be an a non-null atom,  line-thickness should be a positive real number, color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer.  x0, y0, x1, and y1 are the top-left and bottom-right corners of the rectangle and must be real numbers.  Performs work in current thread, which should be the render thread.  Effects of this function only last for the current frame."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type real x0 y0 x1 y1 line-thickness))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (let ((draw-data (im-draw-data scene)))
    (setq x0 (clampf x0))
    (setq y0 (clampf y0))
    (setq x1 (clampf x1))
    (setq y1 (clampf y1))
    (%draw-data-draw-2d-polyline draw-data object-id group t (clampf line-thickness) (canonicalize-color color) (clampf elevation)
				 (list x0 y0 x0 y1 x1 y1 x1 y0))))

;; multicolor-2d-polyline
(defun scene-add-multicolor-2d-polyline-primitive (scene group model-matrix closed? line-thickness vertices &optional (object-id 0) (elevation 0))
  "Retained-mode function, returns a handle for a multicolored 2d polyline primitive.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be an atom, possibly nil (meaning not associated with a group), model-matrix must either be a 3dm:mat4 or nil (nil effectively means identity), closed? should be a boolean, which specifies whether to draw a segment between the last vertex and the first vertex, line-thickness should be a positive real number.  vertices should be of the form (list x0 y0 color0 x1 y1 color1 ... xn yn colorn) where the x's and the y's are vertex points of the polyline and must be real numbers, color values can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer.   Dispatches actual work to render thread.  To delete the polyline, you must delete the primitive using the handle or delete the entire group, if any."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type real line-thickness))
  (declare (type boolean closed?))
  (declare (type sequence vertices))
  (declare (type (or 3dm.f::mat4 3dm.d::mat4 3dm.rat::mat4 null) model-matrix))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type atom group))
  (setq line-thickness (clampf line-thickness))
  (setq elevation (clampf elevation))
  (rm-dispatch-to-render-thread-with-handle (scene draw-data handle)
    (%draw-data-add-multicolor-2d-polyline-primitive
     draw-data handle object-id group (when model-matrix (mcopy-mat4-to-single-float model-matrix)) closed? line-thickness elevation vertices)))

(defun scene-add-multicolor-2d-polyline (scene group closed? line-thickness vertices &optional (object-id 0) (elevation 0))
  "Retained-mode function, adds a multicolored 2d polyline to the draw lists, returns no values.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be a non-null atom,  closed? should be a boolean, which specifies whether to draw a segment between the last vertex and the first vertex, line-thickness should be a positive real number.  vertices should be of the form (list x0 y0 color0 x1 y1 color1 ... xn yn colorn) where the x's and the y's are vertex points of the polyline and must be real numbers, color values can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer.   Dispatches actual work to render thread.  To delete the polyline, you must delete the entire group."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type real line-thickness))
  (declare (type boolean closed?))
  (declare (type sequence vertices))
  (declare (type (and atom t) group))
  (setq line-thickness (clampf line-thickness))
  (setq elevation (clampf elevation))
  (rm-dispatch-to-render-thread (scene draw-data)
    (%draw-data-add-multicolor-2d-polyline draw-data object-id group closed? line-thickness elevation vertices)))

(defun scene-draw-multicolor-2d-polyline (scene group closed? line-thickness vertices &optional (object-id 0) (elevation 0))
  "Immediate-mode function, draws a multicolored 2d polyline, returns no values.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be a non-null atom,  closed? should be a boolean, which specifies whether to draw a segment between the last vertex and the first vertex, line-thickness should be a positive real number.  vertices should be of the form (list x0 y0 color0 x1 y1 color1 ... xn yn colorn) where the x's and the y's are vertex points of the polyline and must be real numbers, color values can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer.  Performs work in current thread, which should be the render thread.  Effects of this function only last for the current frame."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type real line-thickness))
  (declare (type boolean closed?))
  (declare (type sequence vertices))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (let ((draw-data (im-draw-data scene)))
    (%draw-data-draw-multicolor-2d-polyline draw-data object-id group closed? (clampf line-thickness) (clampf elevation) vertices)))

(defun scene-add-multicolor-2d-instanced-line-primitive
    (scene group model-matrix closed? line-thickness vertices &optional (object-id 0) (elevation 0))
  "Retained-mode function, returns a handle for a multicolored 2d polyline primitive.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be an atom, possibly nil (meaning not associated with a group), model-matrix must either be a 3dm:mat4 or nil (nil effectively means identity), closed? should be a boolean, which specifies whether to draw a segment between the last vertex and the first vertex, line-thickness should be a positive real number.  vertices should be of the form (list x0 y0 color0 x1 y1 color1 ... xn yn colorn) where the x's and the y's are vertex points of the polyline and must be real numbers, color values can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer.   Dispatches actual work to render thread.  To delete the polyline, you must delete the primitive using the handle or delete the entire group, if any."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type real line-thickness))
  (declare (type boolean closed?))
  (declare (type sequence vertices))
  (declare (type (or 3dm.f::mat4 3dm.d::mat4 3dm.rat::mat4 null) model-matrix))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type atom group))
  (setq line-thickness (clampf line-thickness))
  (setq elevation (clampf elevation))
  (rm-dispatch-to-render-thread-with-handle (scene draw-data handle)
    (%draw-data-add-multicolor-2d-instanced-line-primitive
     draw-data handle object-id group (when model-matrix (mcopy-mat4-to-single-float model-matrix)) closed? line-thickness elevation vertices)))

(defun scene-add-filled-3d-instanced-tube-primitive
    (scene group model-matrix closed? line-thickness color vertices &optional (object-id 0))
  "Retained-mode function, returns a handle for a multicolored 2d polyline primitive.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be an atom, possibly nil (meaning not associated with a group), model-matrix must either be a 3dm:mat4 or nil (nil effectively means identity), closed? should be a boolean, which specifies whether to draw a segment between the last vertex and the first vertex, line-thickness should be a positive real number, color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer.  vertices should be of the form (list x0 y0 z0 x1 y1 z1 ... xn yn zn) where the x's and the y's are vertex points of the polyline and must be real numbers, or a 32 bit unsigned integer.   Dispatches actual work to render thread.  To delete the polyline, you must delete the primitive using the handle or delete the entire group, if any."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type real line-thickness))
  (declare (type boolean closed?))
  (declare (type sequence vertices))
  (declare (type (or 3dm.f::mat4 3dm.d::mat4 3dm.rat::mat4 null) model-matrix))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type atom group))
  (setq line-thickness (clampf line-thickness))
  (setq color (canonicalize-color color))
  (rm-dispatch-to-render-thread-with-handle (scene draw-data handle)
    (%draw-data-add-filled-3d-instanced-tube-primitive
     draw-data handle object-id group (when model-matrix (mcopy-mat4-to-single-float model-matrix)) closed? line-thickness color vertices)))

(defun scene-add-multicolor-3d-instanced-tube-primitive
    (scene group model-matrix closed? line-thickness vertices &optional (object-id 0))
  "Retained-mode function, returns a handle for a multicolored
3d instanced tube primitive. Vertices should be of the form
(list x0 y0 z0 color0 x1 y1 z1 color1 ... xn yn zn colorn).
Colors are interpolated between adjacent vertices."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type real line-thickness))
  (declare (type boolean closed?))
  (declare (type sequence vertices))
  (declare (type (or 3dm.f::mat4 3dm.d::mat4 3dm.rat::mat4 null) model-matrix))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type atom group))
  (setq line-thickness (clampf line-thickness))
  (rm-dispatch-to-render-thread-with-handle
      (scene draw-data handle)
    (%draw-data-add-multicolor-3d-instanced-tube-primitive
     draw-data handle object-id group
     (when model-matrix
       (mcopy-mat4-to-single-float model-matrix))
     closed? line-thickness vertices)))

(defun scene-draw-filled-foreground-3d-instanced-line-primitive
    (scene group closed? line-thickness color vertices &optional (object-id 0))
  (declare (type krma-essential-scene-mixin scene))
  (declare (type real line-thickness))
  (declare (type boolean closed?))
  (declare (type sequence vertices))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type atom group))
  (setq line-thickness (clampf line-thickness))
  (setq color (canonicalize-color color))
  (let ((draw-data (im-draw-data scene)))
    (%draw-data-draw-filled-foreground-3d-instanced-line-primitive
     draw-data object-id group closed? line-thickness color vertices)))

(defun scene-draw-multicolor-foreground-3d-instanced-line-primitive
    (scene group closed? line-thickness vertices
     &optional (object-id 0))
  "Immediate-mode function, draws a multicolored foreground
3d instanced line primitive. Vertices should be of the form
(list x0 y0 z0 color0 x1 y1 z1 color1 ... xn yn zn colorn).
Colors are interpolated between adjacent vertices."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type real line-thickness))
  (declare (type boolean closed?))
  (declare (type sequence vertices))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type atom group))
  (setq line-thickness (clampf line-thickness))
  (let ((draw-data (im-draw-data scene)))
    (%draw-data-draw-multicolor-foreground-3d-instanced-line-primitive
     draw-data object-id group closed? line-thickness vertices)))

;; 2d-circular-arc
(defun scene-add-2d-circular-arc-primitive (scene group model-matrix closed? line-thickness color
                                            center-x center-y radius start-angle end-angle
                                            number-of-segments &optional (object-id 0) (elevation 0))
  "Retained-mode function, returns a handle for a 2d circular arc outline primitive.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be an atom, possibly nil (meaning not associated with a group), model-matrix must either be a 3dm:mat4 or nil (nil effectively means identity),  closed? should be a boolean, which specifies whether to draw a segment between the last vertex and the first vertex, line-thickness should be a positive real number.  color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer. center-x, and center-y must be real numbers, radius must be a positive real number, start-angle and end-angle are real numbers, measured in radians.  number-of-segments must be a positive integer, and defaults to 64.  Dispatches actual work to render thread.  To delete the arc, you must delete the primitive using the handle or delete the entire group, if any."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type boolean closed?))
  (declare (type real center-x center-y radius start-angle end-angle line-thickness))
  (declare (type (integer 1 #.most-positive-fixnum) number-of-segments))
  (declare (type (or 3dm.f::mat4 3dm.d::mat4 3dm.rat::mat4 null) model-matrix))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type atom group))
  (setq center-x (coerce center-x 'double-float))
  (setq center-y (coerce center-y 'double-float))
  (setq radius (coerce radius 'double-float))
  (setq start-angle (coerce start-angle 'double-float))
  (setq end-angle (coerce end-angle 'double-float))
  (setq color (canonicalize-color color))
  (setq line-thickness (clampf line-thickness))
  (setq elevation (clampf elevation))
  (rm-dispatch-to-render-thread-with-handle (scene draw-data handle)
    (%draw-data-add-2d-circular-arc-primitive draw-data handle object-id group
					      (when model-matrix (mcopy-mat4-to-single-float model-matrix)) closed? line-thickness color elevation
					      center-x center-y radius start-angle end-angle
					      number-of-segments)))

(defun scene-add-2d-circular-arc (scene group closed? line-thickness color
				  center-x center-y radius start-angle end-angle
				  number-of-segments &optional (object-id 0) (elevation 0))
  "Retained-mode function, adds a 2d circular arc outline to the draw lists, returns no values.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be a non-null atom, closed? should be a boolean, which specifies whether to draw a segment between the last vertex and the first vertex, line-thickness should be a positive real number.  color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer. center-x, and center-y must be real numbers, radius must be a positive real number, start-angle and end-angle are real numbers, measured in radians.  Note that in the 2d krma coordinate system, since y increases downwards, a counter-clockwise specified arc will appear on the screen as clockwise.  number-of-segments must be a positive integer, and defaults to 64.  Dispatches actual work to render thread.  To delete the arc, you must delete the entire group."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type boolean closed?))
  (declare (type real center-x center-y radius start-angle end-angle line-thickness))
  (declare (type (integer 1 #.most-positive-fixnum) number-of-segments))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (setq center-x (coerce center-x 'double-float))
  (setq center-y (coerce center-y 'double-float))
  (setq radius (coerce radius 'double-float))
  (setq start-angle (coerce start-angle 'double-float))
  (setq end-angle (coerce end-angle 'double-float))
  (setq color (canonicalize-color color))
  (setq line-thickness (clampf line-thickness))
  (setq elevation (clampf elevation))
  (rm-dispatch-to-render-thread (scene draw-data)
    (%draw-data-add-2d-circular-arc draw-data object-id group closed? line-thickness color elevation
				    center-x center-y radius start-angle end-angle
				    number-of-segments)))

(defun scene-draw-2d-circular-arc (scene group closed? line-thickness color
				   center-x center-y radius start-angle end-angle
                                   number-of-segments &optional (object-id 0) (elevation 0))
  "Immediate-mode function, draws 2d circular arc outline, returns no values.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be a non-null atom, closed? should be a boolean, which specifies whether to draw a segment between the last vertex and the first vertex, line-thickness should be a positive real number.  color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer. center-x, and center-y must be real numbers, radius must be a positive real number, start-angle and end-angle are real numbers, measured in radians.  Note that in the 2d krma coordinate system, since y increases downwards, a counter-clockwise specified arc will appear on the screen as clockwise.  Performs work in current thread, which should be the render thread.  Effects of this function only last for the current frame."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type boolean closed?))
  (declare (type real center-x center-y radius start-angle end-angle))
  (declare (type (integer 1 #.most-positive-fixnum) number-of-segments))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (let ((draw-data (im-draw-data scene)))
    (%draw-data-draw-2d-circular-arc draw-data object-id group closed? (clampf line-thickness) (canonicalize-color color) (clampf elevation)
				     (coerce center-x 'double-float) (coerce center-y 'double-float)
				     (coerce radius 'double-float)
				     (coerce start-angle 'double-float) (coerce end-angle 'double-float)
				     number-of-segments)))

;; 2d-circle
(defun scene-add-2d-circle-primitive (scene group model-matrix line-thickness color
                                      center-x center-y radius
                                      number-of-segments &optional (object-id 0) (elevation 0))
  "Retained-mode function, returns a handle for a 2d circle outline primitive.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be an atom, possibly nil (meaning not associated with a group), model-matrix must either be a 3dm:mat4 or nil (nil effectively means identity),  line-thickness should be a positive real number.  color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer. center-x, and center-y must be real numbers, radius must be a positive real number.  Note that in the 2d krma coordinate system, since y increases downwards, a counter-clockwise specified arc will appear on the screen as clockwise.  number-of-segments must be a positive integer, and defaults to 64. Dispatches actual work to render thread.  To delete the arc, you must delete the primitive using the handle or delete the entire group, if any."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type real center-x center-y radius line-thickness))
  (declare (type (integer 1 #.most-positive-fixnum) number-of-segments))
  (declare (type (or 3dm.f::mat4 3dm.d::mat4 3dm.rat::mat4 null) model-matrix))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type atom group))
  (setq color (canonicalize-color color))
  (setq center-x (coerce center-x 'double-float))
  (setq center-y (coerce center-y 'double-float))
  (setq radius (coerce radius 'double-float))
  (setq line-thickness (clampf line-thickness))
  (setq elevation (clampf elevation))
  (rm-dispatch-to-render-thread-with-handle (scene draw-data handle)
    (%draw-data-add-2d-circle-primitive draw-data handle object-id group
					(when model-matrix (mcopy-mat4-to-single-float model-matrix)) line-thickness color elevation
					center-x center-y radius
					number-of-segments)))

(defun scene-add-2d-circle (scene group line-thickness color
			    center-x center-y radius
			    number-of-segments &optional (object-id 0) (elevation 0))
  "Retained-mode function, adds a 2d circle outline to the draw lists, returns no values.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be a non-null atom, line-thickness should be a positive real number.  color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer. center-x, and center-y must be real numbers, radius must be a positive real number.  number-of-segments must be a positive integer, and defaults to 64.  Dispatches actual work to render thread.  To delete the arc, you must delete the entire group."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type real center-x center-y radius line-thickness))
  (declare (type (integer 1 #.most-positive-fixnum) number-of-segments))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (setq color (canonicalize-color color))
  (setq center-x (coerce center-x 'double-float))
  (setq center-y (coerce center-y 'double-float))
  (setq radius (coerce radius 'double-float))
  (setq line-thickness (clampf line-thickness))
  (setq elevation (clampf elevation))
  (rm-dispatch-to-render-thread (scene draw-data)
    (%draw-data-add-2d-circle draw-data object-id
			      group line-thickness color elevation
			      center-x center-y radius
			      number-of-segments)))

(defun scene-draw-2d-circle (scene group line-thickness color
			     center-x center-y radius
                             number-of-segments &optional (object-id 0) (elevation 0))
  "Immediate-mode function, draws a 2d circle outline, returns no values.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be a non-null atom, line-thickness should be a positive real number.  color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer. center-x, and center-y must be real numbers, radius must be a positive real number.  number-of-segments must be a positive integer, and defaults to 64.  Performs work in current thread, which should be the render thread.  Effects of this function only last for the current frame."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type real center-x center-y radius))
  (declare (type (integer 1 #.most-positive-fixnum) number-of-segments))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (let ((draw-data (im-draw-data scene)))
    (%draw-data-draw-2d-circle draw-data object-id group (clampf line-thickness) (canonicalize-color color) (clampf elevation)
			       (coerce center-x 'double-float) (coerce center-y 'double-float)
			       (coerce radius 'double-float)
			       number-of-segments)))

;; 3d-polyline
(defun scene-add-3d-polyline-primitive (scene group model-matrix closed? line-thickness color vertices &optional (object-id 0))
  "Retained-mode function, returns a handle for a 3d polyline primitive.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be an atom, possibly nil (meaning not associated with a group), model-matrix must either be a 3dm:mat4 or nil (nil effectively means identity), closed? should be a boolean, which specifies whether to draw a segment between the last vertex and the first vertex, line-thickness should be a positive real number, color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer.  vertices should be of the form (list x0 y0 z0 x1 y1 z1 ... xn yn zn) where the x, y and z's are the vertex points of the polyline and must be real numbers.   Dispatches actual work to render thread.  To delete the polyline, you must delete the primitive using the handle or delete the entire group, if any."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type real line-thickness))
  (declare (type sequence vertices))
  (declare (type (or 3dm.f::mat4 3dm.d::mat4 3dm.rat::mat4 null) model-matrix))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type atom group))
  (setq color (canonicalize-color color))
  (setq line-thickness (clampf line-thickness))
  (rm-dispatch-to-render-thread-with-handle (scene draw-data handle)
    (%draw-data-add-3d-polyline-primitive draw-data handle object-id group (when model-matrix (mcopy-mat4-to-single-float model-matrix)) closed? line-thickness color vertices)))

(defun scene-add-3d-polyline (scene group closed? line-thickness color vertices &optional (object-id 0))
  "Retained-mode function, adds a 3d polyline to the draw lists.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be a non-null atom,  closed? should be a boolean, which specifies whether to draw a segment between the last vertex and the first vertex, line-thickness should be a positive real number, color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer.  vertices should be of the form (list x0 y0 z0 x1 y1 z1 ... xn yn zn) where the x, y and z's are the vertex points of the polyline and must be real numbers.   Dispatches actual work to render thread.  To delete the polyline, you must delete the entire group."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type real line-thickness))
  (declare (type sequence vertices))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (setq color (canonicalize-color color))
  (setq line-thickness (clampf line-thickness))
  (rm-dispatch-to-render-thread (scene draw-data)
    (%draw-data-add-3d-polyline draw-data object-id group closed? line-thickness color vertices)))

(defun scene-draw-3d-polyline (scene group closed? line-thickness color vertices &optional (object-id 0))
  "Immediate-mode function, draws a 3d polyline.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be a non-null atom,  closed? should be a boolean, which specifies whether to draw a segment between the last vertex and the first vertex, line-thickness should be a positive real number, color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer.  vertices should be of the form (list x0 y0 z0 x1 y1 z1 ... xn yn zn) where the x, y and z's are the vertex points of the polyline and must be real numbers.   Performs work in current thread, which should be the render thread.  Effects of this function only last for the current frame."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type real line-thickness))
  (declare (type boolean closed?))
  (declare (type sequence vertices))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (let ((draw-data (im-draw-data scene)))
    (%draw-data-draw-3d-polyline draw-data object-id group closed? (clampf line-thickness) (canonicalize-color color) vertices)))

;; multicolor-3d-polyline
(defun scene-add-multicolor-3d-polyline-primitive (scene group model-matrix closed? line-thickness vertices &optional (object-id 0))
  "Retained-mode function, returns a handle for a multicolored 3d polyline primitive.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be an atom, possibly nil (meaning not associated with a group), model-matrix must either be a 3dm:mat4 or nil (nil effectively means identity), closed? should be a boolean, which specifies whether to draw a segment between the last vertex and the first vertex, line-thickness should be a positive real number.  vertices should be of the form (list x0 y0 z0 color0 x1 y1 z1 color1 ... xn yn zn colorn) where the x, y and z's are vertex points of the polyline and must be real numbers, color values can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer.   Dispatches actual work to render thread.  To delete the polyline, you must delete the primitive using the handle or delete the entire group, if any."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type real line-thickness))
  (declare (type boolean closed?))
  (declare (type sequence vertices))
  (declare (type (or 3dm.f::mat4 3dm.d::mat4 3dm.rat::mat4 null) model-matrix))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type atom group))
  (setq line-thickness (clampf line-thickness))
  (rm-dispatch-to-render-thread-with-handle (scene draw-data handle)
    (%draw-data-add-multicolor-3d-polyline-primitive draw-data handle object-id group (when model-matrix (mcopy-mat4-to-single-float model-matrix)) closed? line-thickness vertices)))

(defun scene-add-multicolor-3d-polyline (scene group closed? line-thickness vertices &optional (object-id 0))
  "Retained-mode function, adds a multicolored 3d polyline to the draw lists, returns no values.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be a non-null atom,  closed? should be a boolean, which specifies whether to draw a segment between the last vertex and the first vertex, line-thickness should be a positive real number.  vertices should be of the form (list x0 y0 z0 color0 x1 y1 z1 color1 ... xn yn zn colorn) where the x, y and z's are vertex points of the polyline and must be real numbers, color values can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer.   Dispatches actual work to render thread.  To delete the polyline, you must delete the entire group."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type real line-thickness))
  (declare (type boolean closed?))
  (declare (type sequence vertices))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (setq line-thickness (clampf line-thickness))
  (rm-dispatch-to-render-thread (scene draw-data)
    (%draw-data-add-multicolor-3d-polyline draw-data object-id group closed? line-thickness vertices)))

(defun scene-draw-multicolor-3d-polyline (scene group closed? line-thickness vertices &optional (object-id 0))
  "Immediate-mode function, draws a multicolored 3d polyline, returns no values.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be a non-null atom,  closed? should be a boolean, which specifies whether to draw a segment between the last vertex and the first vertex, line-thickness should be a positive real number.  vertices should be of the form (list x0 y0 z0 color0 x1 y1 z1 color1 ... xn yn zn colorn) where the x, y and z's are vertex points of the polyline and must be real numbers, color values can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer.  Performs work in current thread, which should be the render thread.  Effects of this function only last for the current frame."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type real line-thickness))
  (declare (type boolean closed?))
  (declare (type sequence vertices))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (let ((draw-data (im-draw-data scene)))
    (%draw-data-draw-multicolor-3d-polyline draw-data object-id group closed? (clampf line-thickness) vertices)))

;; filled-2d-triangle-list
(defun scene-add-filled-2d-triangle-list-primitive (scene group model-matrix color vertices &optional (object-id 0) (elevation 0))
  "Retained-mode function, returns a handle for a filled 2d triangle list primitive.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be an atom, possibly nil (meaning not associated with a group), model-matrix must either be a 3dm:mat4 or nil (nil effectively means identity),   color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer, vertices must be of the form (list x00 y00  x10 y10 x20 y20 x01 y01 x11 y11 x21 y21 ... x0n y0n x1n y1n x2n y2n) where the x and y values represent vertices of a triangle in a series of triangles and must be real numbers,    Dispatches actual work to render thread.  To delete the triangle list, you must delete the primitive using the handle or delete the entire group, if any."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type sequence vertices))
  (declare (type (or 3dm.f::mat4 3dm.d::mat4 3dm.rat::mat4 null) model-matrix))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type atom group))
  (setq color (canonicalize-color color))
  (setq elevation (clampf elevation))
  (rm-dispatch-to-render-thread-with-handle (scene draw-data handle)
    (%draw-data-add-filled-2d-triangle-list-primitive
     draw-data handle object-id group (when model-matrix (mcopy-mat4-to-single-float model-matrix)) color elevation vertices)))

(defun scene-add-filled-2d-triangle-list (scene group color vertices &optional (object-id 0) (elevation 0))
  "Retained-mode function, adds a filled 2d triangle list to the draw-lists.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be a non-null atom, color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer, vertices must be of the form (list x00 y00  x10 y10 x20 y20 x01 y01 x11 y11 x21 y21 ... x0n y0n x1n y1n x2n y2n) where the x and y values represent vertices of a triangle in a series of triangles and must be real numbers,    Dispatches actual work to render thread.  To delete the triangle list, you must delete the entire group."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type sequence vertices))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (setq color (canonicalize-color color))
  (setq elevation (clampf elevation))
  (rm-dispatch-to-render-thread (scene draw-data)
    (%draw-data-add-filled-2d-triangle-list draw-data object-id group color elevation vertices)))

(defun scene-draw-filled-2d-triangle-list (scene group color vertices &optional (object-id 0) (elevation 0))
  "Immediate-mode function, draws a filled 2d triangle list.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be a non-null atom, color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer, vertices must be of the form (list x00 y00  x10 y10 x20 y20 x01 y01 x11 y11 x21 y21 ... x0n y0n x1n y1n x2n y2n) where the x and y values represent vertices of a triangle in a series of triangles and must be real numbers,   Performs work in current thread, which should be the render thread.  Effects of this function only last for the current frame."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type sequence vertices))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (let ((draw-data (im-draw-data scene)))
    (%draw-data-draw-filled-2d-triangle-list draw-data object-id group (canonicalize-color color) (clampf elevation) vertices)))

(defun scene-add-field-2d-triangle-list-primitive
    (scene group model-matrix texture color field-data vertices
     &optional (object-id 0) (elevation 0))
  "Retained-mode function, returns a handle for a 2d scalar
field triangle list primitive. Vertices are supplied as a flat
list of x, y, u and v components. Texture supplies the field
color map. Dispatches actual work to the render thread."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type sequence vertices))
  (declare (type (or 3dm.f::mat4 3dm.d::mat4 3dm.rat::mat4 null)
                 model-matrix))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type atom group))
  (declare (type field-data field-data))
  (setq color (canonicalize-color color))
  (setq elevation (clampf elevation))
  (rm-dispatch-to-render-thread-with-handle (scene draw-data handle)
    (%draw-data-add-field-2d-triangle-list-primitive
     draw-data handle object-id group
     (when model-matrix (mcopy-mat4-to-single-float model-matrix))
     texture color field-data elevation vertices)))


(defun scene-add-field-2d-triangle-list
    (scene group texture color field-data vertices
     &optional (object-id 0) (elevation 0))
  "Retained-mode function, adds a 2d scalar field triangle list
to the draw-lists. Vertices are supplied as a flat list of
x, y, u and v components. Texture supplies the field color map.
Dispatches actual work to the render thread.
To delete the triangle list, delete the entire group."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type sequence vertices))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (declare (type field-data field-data))
  (setq color (canonicalize-color color))
  (setq elevation (clampf elevation))
  (rm-dispatch-to-render-thread (scene draw-data)
    (%draw-data-add-field-2d-triangle-list
     draw-data object-id group texture color
     field-data elevation vertices)))


(defun scene-draw-field-2d-triangle-list
    (scene group texture color field-data vertices
     &optional (object-id 0) (elevation 0))
  "Immediate-mode function, draws a 2d scalar field triangle
list. Vertices are supplied as a flat list of x, y, u and v
components. Texture supplies the field color map.
Performs work in the current thread, which should be the
render thread. Effects last only for the current frame."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type sequence vertices))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (declare (type field-data field-data))
  (%draw-data-draw-field-2d-triangle-list
   (im-draw-data scene) object-id group texture
   (canonicalize-color color) field-data
   (clampf elevation) vertices))

;; filled-2d-triangle-strip
(defun scene-add-filled-2d-triangle-strip-primitive (scene group model-matrix color vertices &optional (object-id 0) (elevation 0))
  "Retained-mode function, returns a handle for a filled 2d triangle strip primitive.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be an atom, possibly nil (meaning not associated with a group), model-matrix must either be a 3dm:mat4 or nil (nil effectively means identity),   color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer, vertices must be of the form (list x0 y0  x1 y1 ... xn yn) where the x and y values represent successive vertices of a triangle strip and must be real numbers,    Dispatches actual work to render thread.  To delete the triangle strip, you must delete the primitive using the handle or delete the entire group, if any."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type sequence vertices))
  (declare (type (or 3dm.f::mat4 3dm.d::mat4 3dm.rat::mat4 null) model-matrix))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type atom group))
  (setq color (canonicalize-color color))
  (setq elevation (clampf elevation))
  (rm-dispatch-to-render-thread-with-handle (scene draw-data handle)
    (%draw-data-add-filled-2d-triangle-strip-primitive
     draw-data handle object-id group (when model-matrix (mcopy-mat4-to-single-float model-matrix)) color elevation vertices)))

(defun scene-draw-filled-2d-triangle-strip (scene group color vertices &optional (object-id 0) (elevation 0))
  "Immediate-mode function, draws a filled 2d triangle strip.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be a non-null atom,    color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer, vertices must be of the form (list x0 y0  x1 y1 ... xn yn) where the x and y values represent successive vertices of a triangle strip and must be real numbers.  Performs work in current thread, which should be the render thread.  Effects of this function only last for the current frame."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type sequence vertices))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (let ((draw-data (im-draw-data scene)))
    (declare (type immediate-mode-draw-data draw-data))
    ;; we add the primitive/cmd without a handle:
    (with-next-draw-list (draw-list cmd-vector
				    (draw-data-2d-triangle-strip-draw-list draw-data)
				    (make-instance '3d-vertex-draw-list))
      (%draw-list-add-filled-2d-triangle-strip draw-list cmd-vector nil object-id group nil (canonicalize-color color) (clampf elevation) vertices))))

;; filled-2d-rectangle-list
(defun scene-add-filled-2d-rectangle-list-primitive (scene group model-matrix color vertices &optional (object-id 0) (elevation 0))
  "Retained-mode function, returns a handle for a filled 2d rectangle list primitive.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be an atom, possibly nil (meaning not associated with a group), model-matrix must either be a 3dm:mat4 or nil (nil effectively means identity), color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer, vertices must be of the form (list x00 y00 x10 y10 x10 y10 x11 y11 ... x0n y0n x1n y1n) where  each pair of successive x and y's represent the top-left corner followed by the bottom-right corner of each rectangle and must be real numbers.  Dispatches actual work to render thread.  To delete the rectangle list, you must delete the primitive using the handle or delete the entire group, if any."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type sequence vertices))
  (declare (type (or 3dm.f::mat4 3dm.d::mat4 3dm.rat::mat4 null) model-matrix))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type atom group))
  (setq color (canonicalize-color color))
  (setq elevation (clampf elevation))
  (rm-dispatch-to-render-thread-with-handle (scene draw-data handle)
    (%draw-data-add-filled-2d-rectangle-list-primitive
     draw-data handle object-id group (when model-matrix (mcopy-mat4-to-single-float model-matrix)) color elevation vertices)))

(defun scene-add-filled-2d-rectangle-list (scene group color vertices &optional (object-id 0) (elevation 0))
  "Retained-mode function, adds a  filled 2d rectangle list to the draw-lists.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be a non-null atom, color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer, vertices must be of the form (list x00 y00 x10 y10 x10 y10 x11 y11 ... x0n y0n x1n y1n) where  each pair of successive x and y's represent the top-left corner followed by the bottom-right corner of each rectangle and must be real numbers.  Dispatches actual work to render thread.  To delete the rectangle list, you must delete the entire group."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type sequence vertices))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (setq color (canonicalize-color color))
  (setq elevation (clampf elevation))
  (rm-dispatch-to-render-thread (scene draw-data)
    (%draw-data-add-filled-2d-rectangle-list draw-data object-id group color elevation vertices)))

(defun scene-draw-filled-2d-rectangle-list (scene group color vertices &optional (object-id 0) (elevation 0))
  "Immediate-mode function, draws a  filled 2d rectangle list.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be a non-null atom, color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer, vertices must be of the form (list x00 y00 x10 y10 x10 y10 x11 y11 ... x0n y0n x1n y1n) where  each pair of successive x and y's represent the top-left corner followed by the bottom-right corner of each rectangle and must be real numbers.  Performs work in current thread, which should be the render thread.  Effects of this function only last for the current frame."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type sequence vertices))
  (declare (type (and atom t) group))
  (let ((draw-data (im-draw-data scene)))
    (%draw-data-draw-filled-2d-rectangle-list draw-data object-id group (canonicalize-color color) (clampf elevation) vertices)))

;; textured-2d-rectangle-list
(defun scene-add-textured-2d-rectangle-list-primitive (scene group model-matrix texture color vertices &optional (object-id 0) (elevation 0))
  "Retained-mode function, returns a handle for a textured 2d rectangle list primitive.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be an atom, possibly nil (meaning not associated with a group), model-matrix must either be a 3dm:mat4 or nil (nil effectively means identity), texture should be a texture such as return from make-vulkan-texture, color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer, vertices must be of the form (list x00 y00 u00 v00 x10 y10 u10 v10 x01 y01 u01 v01 x11 y11 u11 v11 ... x0n y0n u0n v0n x1n y1n u1n v1n) where  each pair of successive x, y, u and v represent the top-left corner followed by the bottom-right corner of each rectangle with their normalized texture coordinates, and must be real numbers.  There must be at least one pair of the sequence x, y, u, v.  Dispatches actual work to render thread.  To delete the rectangle list, you must delete the primitive using the handle or delete the entire group, if any."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type sequence vertices))
  (declare (type (or 3dm.f::mat4 3dm.d::mat4 3dm.rat::mat4 null) model-matrix))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type atom group))
  (setq color (canonicalize-color color))
  (setq elevation (clampf elevation))
  (rm-dispatch-to-render-thread-with-handle (scene draw-data handle)
    (%draw-data-add-textured-2d-rectangle-list-primitive
     draw-data handle object-id group (when model-matrix (mcopy-mat4-to-single-float model-matrix)) texture color elevation vertices)))

(defun scene-add-textured-2d-rectangle-list (scene group texture color vertices &optional (object-id 0) (elevation 0))
  "Retained-mode function, adds a textured 2d rectangle list to the draw-lists.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be a non-null atom, texture should be a texture such as return from make-vulkan-texture, color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer, vertices must be of the form (list x00 y00 u00 v00 x10 y10 u10 v10 x01 y01 u01 v01 x11 y11 u11 v11 ... x0n y0n u0n v0n x1n y1n u1n v1n) where  each pair of successive x, y, u and v represent the top-left corner followed by the bottom-right corner of each rectangle with their normalized texture coordinates, and must be real numbers.  There must be at least one pair of the sequence x, y, u, v.  Dispatches actual work to render thread.  To delete the rectangle list, you must delete the entire group."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type sequence vertices))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (setq color (canonicalize-color color))
  (setq elevation (clampf elevation))
  (rm-dispatch-to-render-thread (scene draw-data)
    (%draw-data-add-textured-2d-rectangle-list draw-data object-id group texture color elevation vertices)))

(defun scene-draw-textured-2d-rectangle-list (scene group texture color vertices &optional (object-id 0) (elevation 0))
  "Immediate-mode function, draws a textured 2d rectangle list.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be a non-null atom, texture should be a texture such as return from make-vulkan-texture, color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer, vertices must be of the form (list x00 y00 u00 v00 x10 y10 u10 v10 x01 y01 u01 v01 x11 y11 u11 v11 ... x0n y0n u0n v0n x1n y1n u1n v1n) where  each pair of successive x, y, u and v represent the top-left corner followed by the bottom-right corner of each rectangle with their normalized texture coordinates, and must be real numbers.  There must be at least one pair of the sequence x, y, u, v.  Performs work in current thread, which should be the render thread.  Effects of this function only last for the current frame."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type sequence vertices))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (%draw-data-draw-textured-2d-rectangle-list
   (im-draw-data scene) object-id group texture (canonicalize-color color) (clampf elevation) vertices))

(defun scene-add-field-2d-rectangle-list-primitive
    (scene group model-matrix texture color field-data vertices
     &optional (object-id 0) (elevation 0))
  "Retained-mode function, returns a handle for a 2d scalar
field rectangle list primitive. Vertices are supplied as a flat
list of x0, y0, u0, v0, x1, y1, u1 and v1 components for each
rectangle, specifying opposite corners and their corresponding
parametric coordinates. Texture supplies the field color map.
Dispatches actual work to the render thread."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type sequence vertices))
  (declare (type (or 3dm.f::mat4 3dm.d::mat4 3dm.rat::mat4 null) model-matrix))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type atom group))
  (declare (type field-data field-data))
  (setq color (canonicalize-color color))
  (setq elevation (clampf elevation))
  (rm-dispatch-to-render-thread-with-handle (scene draw-data handle)
    (%draw-data-add-field-2d-rectangle-list-primitive
     draw-data handle object-id group
     (when model-matrix (mcopy-mat4-to-single-float model-matrix))
     texture color field-data elevation vertices)))


(defun scene-add-field-2d-rectangle-list
    (scene group texture color field-data vertices
     &optional (object-id 0) (elevation 0))
  "Retained-mode function, adds a 2d scalar field rectangle list
to the draw-lists. Vertices are supplied as a flat list of
x0, y0, u0, v0, x1, y1, u1 and v1 components for each rectangle,
specifying opposite corners and their corresponding parametric
coordinates. Texture supplies the field color map.
Dispatches actual work to the render thread.
To delete the rectangle list, delete the entire group."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type sequence vertices))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (declare (type field-data field-data))
  (setq color (canonicalize-color color))
  (setq elevation (clampf elevation))
  (rm-dispatch-to-render-thread (scene draw-data)
    (%draw-data-add-field-2d-rectangle-list
     draw-data object-id group texture color
     field-data elevation vertices)))


(defun scene-draw-field-2d-rectangle-list
    (scene group texture color field-data vertices
     &optional (object-id 0) (elevation 0))
  "Immediate-mode function, draws a 2d scalar field rectangle
list. Vertices are supplied as a flat list of x0, y0, u0, v0,
x1, y1, u1 and v1 components for each rectangle, specifying
opposite corners and their corresponding parametric coordinates.
Texture supplies the field color map.
Performs work in the current thread, which should be the
render thread. Effects last only for the current frame."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type sequence vertices))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (declare (type field-data field-data))
  (%draw-data-draw-field-2d-rectangle-list
   (im-draw-data scene) object-id group texture
   (canonicalize-color color) field-data
   (clampf elevation) vertices))

;; filled-2d-convex-polygon
(defun scene-add-filled-2d-convex-polygon-primitive (scene group model-matrix color vertices &optional (object-id 0) (elevation 0))
  "Retained-mode function, returns a handle for a filled 2d convex polygon primitive.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be an atom, possibly nil (meaning not associated with a group), model-matrix must either be a 3dm:mat4 or nil (nil effectively means identity), color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer, vertices must be of the form (list x0 y0 x1 y1 ... xn yn)  where each successive x and y are the vertices of the polygon, and must be real numbers.  There must be at least three x, y pairs in vertices.  Dispatches actual work to render thread.  To delete the polygon, you must delete the primitive using the handle or delete the entire group, if any."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type sequence vertices))
  (declare (type (or 3dm.f::mat4 3dm.d::mat4 3dm.rat::mat4 null) model-matrix))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type atom group))
  (setq color (canonicalize-color color))
  (setq elevation (clampf elevation))
  (rm-dispatch-to-render-thread-with-handle (scene draw-data handle)
    (%draw-data-add-filled-2d-convex-polygon-primitive
     draw-data handle object-id group (when model-matrix (mcopy-mat4-to-single-float model-matrix)) color elevation vertices)))

(defun scene-add-filled-2d-convex-polygon (scene group color vertices &optional (object-id 0) (elevation 0))
  "Retained-mode function, adds a filled 2d convex polygon to the draw-lists, returns no values.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be a non-null atom, color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer, vertices must be of the form (list x0 y0 x1 y1 ... xn yn)  where each successive x and y are the vertices of the polygon, and must be real numbers.  There must be at least three x, y pairs in vertices.  Dispatches actual work to render thread.  To delete the polygon, you must delete the entire group."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type sequence vertices))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (setq color (canonicalize-color color))
  (setq elevation (clampf elevation))
  (rm-dispatch-to-render-thread (scene draw-data)
    (%draw-data-add-filled-2d-convex-polygon draw-data object-id group color elevation vertices)))

(defun scene-draw-filled-2d-convex-polygon (scene group color vertices &optional (object-id 0) (elevation 0))
  "Immediate-mode function, draws a filled 2d convex polygon, returns no values.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be a non-null atom, color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer, vertices must be of the form (list x0 y0 x1 y1 ... xn yn)  where each successive x and y are the vertices of the polygon, and must be real numbers.  There must be at least three x, y pairs in vertices.  Performs work in current thread, which should be the render thread.  Effects of this function only last for the current frame."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type sequence vertices))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (%draw-data-draw-filled-2d-convex-polygon (im-draw-data scene) object-id group (canonicalize-color color) (clampf elevation) vertices))

;; filled-2d-circle
(declaim (inline compute-circle-vertices))
(defun compute-circle-vertices (fixnum-number-of-segments df-center-x df-center-y df-radius)
  (declare (optimize (speed 3) (safety 0) (debug 3) (compilation-speed 3) (space 0)))
  (declare (type fixnum fixnum-number-of-segments))
  (declare (type double-float df-center-x df-center-y df-radius))
  (let ((theta 0.0d0)
	(step (/ 2pi fixnum-number-of-segments))
	(verts ()))
    (declare (type double-float theta step))
    (declare (type list verts))
    (loop for i from 0 to fixnum-number-of-segments
	  do (let* ((coord-x (clampf (+ df-center-x (* df-radius (cos theta)))))
		    (coord-y (clampf (+ df-center-y (* df-radius (sin theta))))))
	       (push coord-x verts)
	       (push coord-y verts)	       
	       (incf theta step))
	  finally (return (nreverse verts)))))

(defun scene-add-filled-2d-circle-primitive (scene group model-matrix color
                                             center-x center-y radius
					     number-of-sectors &optional (object-id 0) (elevation 0))
  "Retained-mode function, returns a handle for a filled 2d circle primitive.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be an atom, possibly nil (meaning not associated with a group), model-matrix must either be a 3dm:mat4 or nil (nil effectively means identity), color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer, center-x and center-y should be real numbers, radius should be a positive real number, number-of-sectors defaults to 64.  Dispatches actual work to render thread.  To delete the circle, you must delete the primitive using the handle or delete the entire group, if any."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type real center-x center-y radius))
  (declare (type (integer 1 #.most-positive-fixnum) number-of-sectors))
  (declare (type (or 3dm.f::mat4 3dm.d::mat4 3dm.rat::mat4 null) model-matrix))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type atom group))
  (setq center-x (coerce center-x 'double-float))
  (setq center-y (coerce center-y 'double-float))
  (setq radius (coerce radius 'double-float))
  (setq color (canonicalize-color color))
  (setq elevation (clampf elevation))
  (let ((vertices (compute-circle-vertices number-of-sectors center-x center-y radius)))
    (rm-dispatch-to-render-thread-with-handle (scene draw-data handle)
      (%draw-data-add-filled-2d-convex-polygon-primitive
       draw-data handle object-id group (when model-matrix (mcopy-mat4-to-single-float model-matrix)) color elevation vertices))))

(defun scene-add-filled-2d-circle (scene group color
				   center-x center-y radius
				   number-of-sectors &optional (object-id 0) (elevation 0))
  "Retained-mode function, adds a filled 2d circle to the draw lists, returns no values.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be a non-null atom, color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer, center-x and center-y should be real numbers, radius should be a positive real number, number-of-sectors defaults to 64.  Dispatches actual work to render thread.  To delete the circle, you must delete the primitive using the handle or delete the entire group, if any."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type real center-x center-y radius))
  (declare (type (integer 1 #.most-positive-fixnum) number-of-sectors))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (setq center-x (coerce center-x 'double-float))
  (setq center-y (coerce center-y 'double-float))
  (setq radius (coerce radius 'double-float))
  (setq elevation (clampf elevation))
  (let ((vertices (compute-circle-vertices number-of-sectors center-x center-y radius)))
    (rm-dispatch-to-render-thread (scene draw-data)
      (%draw-data-add-filled-2d-convex-polygon draw-data object-id group color elevation vertices))))

(defun scene-draw-filled-2d-circle (scene group color
				    center-x center-y radius
				    number-of-segments &optional (object-id 0) (elevation 0))
  "Immediate-mode function, draws a filled 2d circle.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be a non-null atom, color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer, center-x and center-y should be real numbers, radius should be a positive real number, number-of-sectors defaults to 64.  Performs work in current thread, which should be the render thread.  Effects of this function only last for the current frame."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type real center-x center-y radius))
  (declare (type (integer 1 #.most-positive-fixnum) number-of-segments))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (setq center-x (coerce center-x 'double-float))
  (setq center-y (coerce center-y 'double-float))
  (setq radius (coerce radius 'double-float))
  (let ((vertices (compute-circle-vertices number-of-segments center-x center-y radius)))
    (%draw-data-draw-filled-2d-convex-polygon (im-draw-data scene) object-id group (canonicalize-color color) (clampf elevation) vertices)))

;; filled-3d-triangle-list-flat
(defun scene-add-filled-3d-triangle-list-primitive-flat (scene group model-matrix color vertices &optional (object-id 0))
  "Retained-mode function, returns a handle for a filled 3d triangle list primitive.  Displays with flat shading.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be an atom, possibly nil (meaning not associated with a group), model-matrix must either be a 3dm:mat4 or nil (nil effectively means identity), color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer, vertices must be of the form (list x00 y00 z00 x10 y10 z10 x20 y20 z20 x01 y01 z01 x11 y11 z11 x21 y21 z21... x0n y0n z0n x1n y1n z1n x2n y2n z2n) where the x, y and z values represent vertices of a triangle in a series of triangles and must be real numbers.  There must be at least three sets of x, y and z, and additional vertices come as 3 sets each.  Vertices should be oriented counter clockwise, according to the right-hand-rule, so that the front face is out/up.  Dispatches actual work to render thread.  To delete the triangle list, you must delete the primitive using the handle or delete the entire group, if any."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type sequence vertices))
  (declare (type (or 3dm.f::mat4 3dm.d::mat4 3dm.rat::mat4 null) model-matrix))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type atom group))
  (setq color (canonicalize-color color))
  (rm-dispatch-to-render-thread-with-handle (scene draw-data handle)
    (%draw-data-add-filled-3d-triangle-list-primitive
     draw-data handle object-id group (when model-matrix (mcopy-mat4-to-single-float model-matrix)) color vertices)))

(defun scene-add-filled-3d-triangle-list-flat (scene group color vertices &optional (object-id 0))
  "Retained-mode function, adds a filled 3d triangle list to the draw-lists, returns no values.  Displays with flat shading.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be a non-null atom,    color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer, vertices must be of the form (list x00 y00  z00 x10 y10 z10 x20 y20 z20 x01 y01 z01 x11 y11 z11 x21 y21 z21... x0n y0n z0n x1n y1n z1n x2n y2n z2n) where the x, y and z values represent vertices of a triangle in a series of triangles and must be real numbers.  Vertices should be oriented counter clockwise, according to the right-hand-rule, so that the front face is out/up.  Dispatches actual work to render thread.  To delete the triangle list, you must delete the entire group."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type sequence vertices))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (setq color (canonicalize-color color))
  (rm-dispatch-to-render-thread (scene draw-data)
    (%draw-data-add-filled-3d-triangle-list draw-data object-id group color vertices)))

(defun scene-draw-filled-3d-triangle-list-flat (scene group color vertices &optional (object-id 0))
  "Retained-mode function, adds a filled 3d triangle list to the draw-lists, returns no values.  Displays with flat shading.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be a non-null atom,    color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer, vertices must be of the form (list x00 y00  z00 x10 y10 z10 x20 y20 z20 x01 y01 z01 x11 y11 z11 x21 y21 z21... x0n y0n z0n x1n y1n z1n x2n y2n z2n) where the x, y and z values represent vertices of a triangle in a series of triangles and must be real numbers.  Vertices should be oriented counter clockwise, according to the right-hand-rule, so that the front face is out/up.  Dispatches actual work to render thread.  To delete the triangle list, you must delete the entire group."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type sequence vertices))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (%draw-data-draw-filled-3d-triangle-list (im-draw-data scene) object-id group (canonicalize-color color) vertices))

;; filled-3d-triangle-list-diffuse
(defun scene-add-filled-3d-triangle-list-primitive-diffuse (scene group model-matrix color vertices material &optional (object-id 0))
  "Retained-mode function, returns a handle for a filled 3d triangle list primitive.  Displays with diffuse shading.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be an atom, possibly nil (meaning not associated with a group), model-matrix must either be a 3dm:mat4 or nil (nil effectively means identity), color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer, vertices must be of the form (list x00 y00 z00 nx00 ny00 nz00 x10 y10 z10 nx10 ny10 nz10 x20 y20 z20 nx20 ny20 nz20 x01 y01 z01 nx01 ny01 nz01 x11 y11 z11 nx11 ny11 nz11 x21 y21 z21 nx21 ny21 nz21... x0n y0n z0n nx0n ny0n nz0n x1n y1n z1n nx1n ny1n nz1n x2n y2n z2n nx2n ny2n nz2n) where the x, y and z values represent vertices of a triangle, and nx, ny, and nz values represent normals of that vertex in a series of triangles and must be real numbers.  There must be at least three sets of x, y, z, nx, ny, and nz, and additional vertices come as 3 sets each.  Vertices should be oriented counter clockwise, according to the right-hand-rule, so that the front face is out/up.  Dispatches actual work to render thread.  To delete the triangle list, you must delete the primitive using the handle or delete the entire group, if any."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type sequence vertices))
  (declare (type (or 3dm.f::mat4 3dm.d::mat4 3dm.rat::mat4 null) model-matrix))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type atom group))
  (declare (type (or null material-mixin) material))
  (setq color (canonicalize-color color))
  (rm-dispatch-to-render-thread-with-handle (scene draw-data handle)
    (%draw-data-add-filled-3d-triangle-list-with-normals-primitive
     draw-data handle object-id group (when model-matrix (mcopy-mat4-to-single-float model-matrix)) color vertices material)))

(defun scene-add-filled-3d-triangle-list-diffuse (scene group color vertices &optional (object-id 0))
  "Retained-mode function, adds a filled 3d triangle list to the draw-lists, returns no values.  Displays with diffuse shading.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be a non-null atom, color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer, vertices must be of the form (list x00 y00 z00 nx00 ny00 nz00 x10 y10 z10 nx10 ny10 nz10 x20 y20 z20 nx20 ny20 nz20 x01 y01 z01 nx01 ny01 nz01 x11 y11 z11 nx11 ny11 nz11 x21 y21 z21 nx21 ny21 nz21... x0n y0n z0n nx0n ny0n nz0n x1n y1n z1n nx1n ny1n nz1n x2n y2n z2n nx2n ny2n nz2n) where the x, y and z values represent vertices of a triangle, and nx, ny, and nz values represent normals of that vertex in a series of triangles and must be real numbers.  Vertices should be oriented counter clockwise, according to the right-hand-rule, so that the front face is out/up.  Dispatches actual work to render thread.  To delete the triangle list, you must delete the entire group."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type sequence vertices))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (setq color (canonicalize-color color))
  (rm-dispatch-to-render-thread (scene draw-data)
    (%draw-data-add-filled-3d-triangle-list-with-normals draw-data object-id group color vertices)))

(defun scene-draw-filled-3d-triangle-list-diffuse (scene group color vertices &optional (object-id 0))
  "Immediate-mode function, draws a filled 3d triangle list, returns no values.  Displays with diffuse shading.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be a non-null atom, color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer, vertices must be of the form (list x00 y00 z00 nx00 ny00 nz00 x10 y10 z10 nx10 ny10 nz10 x20 y20 z20 nx20 ny20 nz20 x01 y01 z01 nx01 ny01 nz01 x11 y11 z11 nx11 ny11 nz11 x21 y21 z21 nx21 ny21 nz21... x0n y0n z0n nx0n ny0n nz0n x1n y1n z1n nx1n ny1n nz1n x2n y2n z2n nx2n ny2n nz2n) where the x, y and z values represent vertices of a triangle, and nx, ny, and nz values represent normals of that vertex in a series of triangles and must be real numbers.  Vertices should be oriented counter clockwise, according to the right-hand-rule, so that the front face is out/up.  Performs work in current thread, which should be the render thread.  Effects of this function only last for the current frame."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type sequence vertices))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (%draw-data-draw-filled-3d-triangle-list-with-normals (im-draw-data scene) object-id group (canonicalize-color color) vertices))

;; filled-3d-triangle-strip-flat
(defun scene-add-filled-3d-triangle-strip-primitive-flat (scene group model-matrix color vertices &optional (object-id 0))
  "Retained-mode function, returns a handle for a filled 3d triangle strip primitive.  Displays with flat shading.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be an atom, possibly nil (meaning not associated with a group), model-matrix must either be a 3dm:mat4 or nil (nil effectively means identity), color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer, vertices must be of the form (list x0 y0 z0 x1 y1 z1... xn yn zn) where the x, y and z values represent successive vertices of a triangle strip and must be real numbers.  There must be at least three vertices.  Dispatches actual work to render thread.  To delete the triangle strip, you must delete the primitive using the handle or delete the entire group, if any."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type sequence vertices))
  (declare (type (or 3dm.f::mat4 3dm.d::mat4 3dm.rat::mat4 null) model-matrix))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type atom group))
  (setq color (canonicalize-color color))
  (rm-dispatch-to-render-thread-with-handle (scene draw-data handle)
    (%draw-data-add-filled-3d-triangle-strip-primitive draw-data handle object-id group (when model-matrix (mcopy-mat4-to-single-float model-matrix)) color vertices)))

;; triangle strips do not have pseudo-cmds and therefore will
;; not have scene-add-filled-3d-triangle-strip-flat

;; filled-3d-triangle-strip-diffuse
(defun scene-add-filled-3d-triangle-strip-primitive-diffuse (scene group model-matrix color vertices material &optional (object-id 0))
  "Retained-mode function, returns a handle for a filled 3d triangle strip primitive.  Displays with diffuse shading.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be an atom, possibly nil (meaning not associated with a group), model-matrix must either be a 3dm:mat4 or nil (nil effectively means identity),   color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer, vertices must be of the form (list x0 y0 z0  x1 y1 z1 ... xn yn zn) where the x, y and z values represent successive vertices of a triangle strip and must be real numbers.  There must be at least three vertices.  light-position must either be a 3d-vectors:vec4 or null.  Dispatches actual work to render thread.  To delete the triangle strip, you must delete the primitive using the handle or delete the entire group, if any."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type sequence vertices))
  (declare (type (or 3dm.f::mat4 3dm.d::mat4 3dm.rat::mat4 null) model-matrix))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type atom group))
  (declare (type (or null material-mixin) material))
  (setq color (canonicalize-color color))
  (rm-dispatch-to-render-thread-with-handle (scene draw-data handle)
    (%draw-data-add-filled-3d-triangle-strip-with-normals-primitive
     draw-data handle object-id group (when model-matrix (mcopy-mat4-to-single-float model-matrix)) color vertices material)))

(defun scene-draw-filled-3d-triangle-strip-diffuse (scene group color vertices &optional (object-id 0))
  "Retained-mode function, returns a handle for a filled 3d triangle strip primitive.  Displays with diffuse shading.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be a non-null atom, color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer, vertices must be of the form (list x0 y0 z0  x1 y1 z1 ... xn yn zn) where the x, y and z values represent successive vertices of a triangle strip and must be real numbers.  There must be at least three vertices.  Performs work in current thread, which should be the render thread.  Effects of this function only last for the current frame."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type sequence vertices))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (let ((draw-data (im-draw-data scene)))
    (declare (type immediate-mode-draw-data draw-data))
    ;; we add the primitive/cmd without a handle:
    (with-next-draw-list (draw-list cmd-vector
				    (draw-data-3d-triangle-strip-with-normals-draw-list draw-data)
				    (make-instance '3d-vertex-with-normal-draw-list))
      (%draw-list-add-filled-3d-triangle-strip-with-normals
       draw-list cmd-vector nil object-id group nil (canonicalize-color color) vertices nil))))

;; filled-3d-convex-polygon-diffuse
(defun scene-add-filled-3d-convex-polygon-primitive-diffuse (scene group model-matrix color vertices material &optional (object-id 0))
  "Retained-mode function, returns a handle for a filled 3d convex polygon primitive.  Displays with diffuse shading.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be an atom, possibly nil (meaning not associated with a group), model-matrix must either be a 3dm:mat4 or nil (nil effectively means identity), color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer  vertices must be of the form (list x0 y0 z0 x1 y1 z1 ... xn yn zn)  where each successive x, y and z are the vertices of the polygon, and must be real numbers.  There must be at least three x, y, z triplets in vertices.  Vertices should be oriented counter clockwise, according to the right-hand-rule, so that the front face is out/up.  Dispatches actual work to render thread.  To delete the polygon, you must delete the primitive using the handle or delete the entire group, if any."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type sequence vertices))
  (declare (type (or 3dm.f::mat4 3dm.d::mat4 3dm.rat::mat4 null) model-matrix))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type atom group))
  (declare (type (or null material-mixin) material))
  (setq color (canonicalize-color color))
  (rm-dispatch-to-render-thread-with-handle (scene draw-data handle)
    (%draw-data-add-filled-3d-convex-polygon-with-normals-primitive
     draw-data handle object-id group (when model-matrix (mcopy-mat4-to-single-float model-matrix)) color vertices material)))

(defun scene-add-filled-3d-convex-polygon-diffuse (scene group color vertices &optional (object-id 0))
  "Retained-mode function, adds a filled 3d convex polygon to the draw-lists, returns no values.  Displays with diffuse shading.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be a non-null atom, color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer, vertices must be of the form (list x0 y0 z0 x1 y1 z1 ... xn yn zn)  where each successive x, y and z are the vertices of the polygon, and must be real numbers.  There must be at least three x, y, z triplets in vertices.  Vertices should be oriented counter clockwise, according to the right-hand-rule, so that the front face is out/up.  Dispatches actual work to render thread.  To delete the polygon, you must delete the entire group."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type sequence vertices))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (setq color (canonicalize-color color))
  (rm-dispatch-to-render-thread (scene draw-data)
    (%draw-data-add-filled-3d-convex-polygon-with-normals draw-data object-id group color vertices)))

(defun scene-draw-filled-3d-convex-polygon-diffuse (scene group color vertices &optional (object-id 0))
  "Immediate-mode function, draws a filled 3d convex polygon, returns no values.  Displays with diffuse shading.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be a non-null atom, color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer, vertices must be of the form (list x0 y0 z0 x1 y1 z1 ... xn yn zn)  where each successive x, y and z are the vertices of the polygon, and must be real numbers.  There must be at least three x, y, z triplets in vertices.  Vertices should be oriented counter clockwise, according to the right-hand-rule, so that the front face is out/up.  Performs work in current thread, which should be the render thread.  Effects of this function only last for the current frame."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type sequence vertices))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (let ((draw-data (im-draw-data scene)))
    (%draw-data-draw-filled-3d-convex-polygon-with-normals draw-data object-id group (canonicalize-color color) vertices)))

;; filled-3d-convex-polygon-flat
(defun scene-add-filled-3d-convex-polygon-primitive-flat (scene group model-matrix color vertices &optional (object-id 0))
  "Retained-mode function, returns a handle for a filled 3d convex polygon primitive.  Displays with flat shading.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be an atom, possibly nil (meaning not associated with a group), model-matrix must either be a 3dm:mat4 or nil (nil effectively means identity), color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer,  vertices should be of the form (list x0 y0 z0 x1 y1 z1 ... xn yn zn) where the x, y and z's represent a vertex of the polygon and must be real numbers.  There must be at least three x, y, z triplets in vertices.  Vertices should be oriented counter clockwise, according to the right-hand-rule, so that the front face is out/up.  Dispatches actual work to render thread.  To delete the polygon, you must delete the primitive using the handle or delete the entire group, if any."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type sequence vertices))
  (declare (type (or 3dm.f::mat4 3dm.d::mat4 3dm.rat::mat4 null) model-matrix))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type atom group))
  (setq color (canonicalize-color color))
  (rm-dispatch-to-render-thread-with-handle (scene draw-data handle)
    (%draw-data-add-filled-3d-convex-polygon-primitive draw-data handle object-id group (when model-matrix (mcopy-mat4-to-single-float model-matrix)) color vertices)))

(defun scene-add-filled-3d-convex-polygon-flat (scene group color vertices &optional (object-id 0))
  "Retained-mode function, adds a filled 3d convex polygon to the draw-lists, returns no values.  Displays with flat shading.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be a non-null atom, color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer, vertices should be of the form (list x0 y0 z0 x1 y1 z1 ... xn yn zn) where the x, y and z's represent a vertex of the polygon and must be real numbers.  There must be at least three x, y, z triplets in vertices.  Vertices should be oriented counter clockwise, according to the right-hand-rule, so that the front face is out/up.  Dispatches actual work to render thread.  To delete the polygon, you must delete the entire group."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type sequence vertices))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (setq color (canonicalize-color color))
  (rm-dispatch-to-render-thread (scene draw-data)
    (%draw-data-add-filled-3d-convex-polygon draw-data object-id group color vertices)))

(defun scene-draw-filled-3d-convex-polygon-flat (scene group color vertices &optional (object-id 0))
  "Immediate-mode function, draws a filled 3d convex polygon, returns no values.  Displays with flat shading.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be a non-null atom, color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer, vertices should be of the form (list x0 y0 z0 x1 y1 z1 ... xn yn zn) where the x, y and z's represent a vertex of the polygon and must be real numbers.  There must be at least three x, y, z triplets in vertices.  Vertices should be oriented counter clockwise, according to the right-hand-rule, so that the front face is out/up.  Performs work in current thread, which should be the render thread.  Effects of this function only last for the current frame."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type sequence vertices))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (let ((draw-data (im-draw-data scene)))
    (%draw-data-draw-filled-3d-convex-polygon
     draw-data object-id group (canonicalize-color color) vertices)))

;; muticolor-3d-convex-polygon-diffuse
(defun scene-add-multicolor-3d-convex-polygon-primitive-diffuse (scene group model-matrix vertices material &optional (object-id 0))
  "Retained-mode function, returns a handle for a multicolored 3d convex polygon primitive.  Displays with diffuse shading.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be an atom, possibly nil (meaning not associated with a group), model-matrix must either be a 3dm:mat4 or nil (nil effectively means identity), vertices must be of the form (list x0 y0 z0 nx0 ny0 nz0 color0 x1 y1 z1 nx1 ny1 nz1 color1 ... xn yn zn nxn nyn nzn colorn)  where each successive x, y z, nx, ny, nz and color are the vertices of the polygon and the normal at that vertex, and must be real numbers, color values can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer.  There must be at least three x, y, z, nx, ny, nz, color seven-tuples in vertices.  Vertices should be oriented counter clockwise, according to the right-hand-rule, so that the front face is out/up.  Dispatches actual work to render thread.  To delete the polygon, you must delete the primitive using the handle or delete the entire group, if any."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type sequence vertices))
  (declare (type (or 3dm.f::mat4 3dm.d::mat4 3dm.rat::mat4 null) model-matrix))
  (declare (type (unsigned-byte 32) object-id))  
  (declare (type atom group))
  (declare (type (or null material-mixin) material))
  (rm-dispatch-to-render-thread-with-handle (scene draw-data handle)
    (%draw-data-add-multicolor-3d-convex-polygon-with-normals-primitive  
     draw-data handle object-id group (when model-matrix (mcopy-mat4-to-single-float model-matrix)) vertices material)))

(defun scene-add-multicolor-3d-convex-polygon-diffuse (scene group vertices &optional (object-id 0))
  "Retained-mode function, adds a multicolored 3d convex polygon to the draw lists, returns no values.  Displays with diffuse shading.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be a non-null atom, vertices must be of the form (list x0 y0 z0 nx0 ny0 nz0 color0 x1 y1 z1 nx1 ny1 nz1 color1 ... xn yn zn nxn nyn nzn colorn)  where each successive x, y z, nx, ny, nz and color are the vertices of the polygon and the normal at that vertex, and must be real numbers, color values can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer.  There must be at least three x, y, z, nx, ny, nz, color seven-tuples in vertices.  Vertices should be oriented counter clockwise, according to the right-hand-rule, so that the front face is out/up.  Dispatches actual work to render thread.  To delete the polygon, you must delete the entire group."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type sequence vertices))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (rm-dispatch-to-render-thread (scene draw-data)
    (%draw-data-add-multicolor-3d-convex-polygon-with-normals draw-data object-id group vertices)))

(defun scene-draw-multicolor-3d-convex-polygon-diffuse (scene group vertices &optional (object-id 0))
  "Immediate-mode function, draws a multicolored 3d convex polygon, returns no values.  Displays with diffuse shading.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be a non-null atom, vertices must be of the form (list x0 y0 z0 nx0 ny0 nz0 color0 x1 y1 z1 nx1 ny1 nz1 color1 ... xn yn zn nxn nyn nzn colorn)  where each successive x, y z, nx, ny, nz and color are the vertices of the polygon and the normal at that vertex, and must be real numbers, color values can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer.  There must be at least three x, y, z, nx, ny, nz, color seven-tuples in vertices.  Vertices should be oriented counter clockwise, according to the right-hand-rule, so that the front face is out/up.  Performs work in current thread, which should be the render thread.  Effects of this function only last for the current frame."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type sequence vertices))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (let ((draw-data (im-draw-data scene)))
    (%draw-data-draw-multicolor-3d-convex-polygon-with-normals draw-data object-id group vertices)))

;; multicolor-3d-convex-polygon-flat
(defun scene-add-multicolor-3d-convex-polygon-primitive-flat (scene group model-matrix vertices &optional (object-id 0))
  "Retained-mode function, returns a handle for a multicolored 3d convex polygon primitive.  Displays with flat shading.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be an atom, possibly nil (meaning not associated with a group), model-matrix must either be a 3dm:mat4 or nil (nil effectively means identity), vertices should be of the form (list x0 y0 z0 color0 x1 y1 z1 color1 ... xn yn zn colorn) where the x, y and z's represent a vertex of the polygon and must be real numbers, color values can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer.  There must be at least three x, y, z, color quads in vertices.  Vertices should be oriented counter clockwise, according to the right-hand-rule, so that the front face is out/up.  Dispatches actual work to render thread.  To delete the polygon, you must delete the primitive using the handle or delete the entire group, if any."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type sequence vertices))
  (declare (type (or 3dm.f::mat4 3dm.d::mat4 3dm.rat::mat4 null) model-matrix))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type atom group))
  (rm-dispatch-to-render-thread-with-handle (scene draw-data handle)
    (%draw-data-add-multicolor-3d-convex-polygon-primitive draw-data handle object-id group (when model-matrix (mcopy-mat4-to-single-float model-matrix)) vertices)))

(defun scene-add-multicolor-3d-convex-polygon-flat (scene group vertices &optional (object-id 0))
  "Retained-mode function, adds a multicolored 3d convex polygon to the draw lists, returns no values.  Displays with flat shading.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be a non-null atom, vertices must be of the form (list x0 y0 z0 color0 x1 y1 z1 color1 ... xn yn zn colorn)  where each successive x, y z and color are the vertices of the polygon, and must be real numbers, color values can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer.  There must be at least three x, y, z, color quads in vertices.  Vertices should be oriented counter clockwise, according to the right-hand-rule, so that the front face is out/up.  Dispatches actual work to render thread.  To delete the polygon, you must delete the entire group."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type sequence vertices))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (rm-dispatch-to-render-thread (scene draw-data)
    (%draw-data-add-multicolor-3d-convex-polygon draw-data object-id group vertices)))

(defun scene-draw-multicolor-3d-convex-polygon-flat (scene group vertices &optional (object-id 0))
  "Immediate-mode function, draws a multicolored 3d convex polygon, returns no values.  Displays with flat shading.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be a non-null atom, vertices should be of the form (list x0 y0 z0 color0 x1 y1 z1 color1 ... xn yn zn colorn) where the x, y and z's represent a vertex of the polygon and must be real numbers, color values can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer.  There must be at least three x, y, z, color quads in vertices.  Vertices should be oriented counter clockwise, according to the right-hand-rule, so that the front face is out/up.  Performs work in current thread, which should be the render thread.  Effects of this function only last for the current frame."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type sequence vertices))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (let ((draw-data (im-draw-data scene)))
    (%draw-data-draw-multicolor-3d-convex-polygon draw-data object-id group vertices)))

;; textured-3d-triangle-list-flat
(defun scene-add-textured-3d-triangle-list-primitive-flat (scene group model-matrix texture color vertices &optional (object-id 0))
  "Retained-mode function, returns a handle for a textured 3d triangle list primitive.  Displays with flat shading.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be an atom, possibly nil (meaning not associated with a group), model-matrix must either be a 3dm:mat4 or nil (nil effectively means identity), texture should be a texture such as return from make-vulkan-texture, color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer, vertices is a list must be composed of sub-sequences of x, y, z, u and v, where u and v are the normalized texture coordinates at that vertex.  There must be at least three sub-sequences of x, y, z, u and v to make a triangle and additional triangles come in 3 sub-sequences each.  Vertices should be oriented counter clockwise, according to the right-hand-rule, so that the front face is out/up.  Dispatches actual work to render thread.  To delete the triangle list, you must delete the primitive using the handle or delete the entire group, if any."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type sequence vertices))
  (declare (type (or 3dm.f::mat4 3dm.d::mat4 3dm.rat::mat4 null) model-matrix))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type atom group))
  (setq color (canonicalize-color color))
  (rm-dispatch-to-render-thread-with-handle (scene draw-data handle)
    (%draw-data-add-textured-3d-triangle-list-primitive draw-data handle object-id group (when model-matrix (mcopy-mat4-to-single-float model-matrix)) texture color vertices)))

(defun scene-add-textured-3d-triangle-list-flat (scene group texture color vertices &optional (object-id 0))
  "Retained-mode function, adds a textured 3d convex polygon to the draw-lists, returns no values.  Displays with flat shading.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be a non-null atom, texture should be a texture such as return from make-vulkan-texture, color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer, vertices is a list and must be composed of sub-sequences of x, y, z, u and v, where u and v are the normalized texture coordinates at that vertex.  There must be at least three sub-sequences of x, y, z, u and v to make a triangle and additional triangles come in 3 sub-sequences each.  Vertices should be oriented counter clockwise, according to the right-hand-rule, so that the front face is out/up.  Dispatches actual work to render thread.  To delete the polygon, you must delete the entire group."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type sequence vertices))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (setq color (canonicalize-color color))
  (rm-dispatch-to-render-thread (scene draw-data)
    (%draw-data-add-textured-3d-triangle-list draw-data object-id group texture color vertices)))

(defun scene-draw-textured-3d-triangle-list-flat (scene group texture color vertices &optional (object-id 0))
  "Immediate-mode function, draws a textured 3d convex polygon, returns no values.  Displays with flat shading.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be a non-null atom, texture should be a texture such as return from make-vulkan-texture, color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer, vertices is a list and must be composed of sub-sequences of x, y, z, u and v, where u and v are the normalized texture coordinates at that vertex.  There must be at least three sub-sequences of x, y, z, u and v to make a triangle and additional triangles come in 3 sub-sequences each.  Vertices should be oriented counter clockwise, according to the right-hand-rule, so that the front face is out/up.  Performs work in current thread, which should be the render thread.  Effects of this function only last for the current frame."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type sequence vertices))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (let ((draw-data (im-draw-data scene)))
    (%draw-data-draw-textured-3d-triangle-list draw-data object-id group texture (canonicalize-color color) vertices)))

(defun scene-add-field-3d-triangle-list-primitive-flat
    (scene group model-matrix texture color field-data vertices
     &optional (object-id 0))
  "Retained-mode function, returns a handle for a 3d scalar field
triangle list primitive. Vertices are supplied as a flat list of
x, y, z, u and v components, where u and v are polynomial
evaluation coordinates. Texture supplies the field color map.
Dispatches actual work to the render thread."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type sequence vertices))
  (declare (type (or 3dm.f::mat4 3dm.d::mat4 3dm.rat::mat4 null)
                 model-matrix))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type atom group))
  (declare (type field-data field-data))
  (setq color (canonicalize-color color))
  (rm-dispatch-to-render-thread-with-handle (scene draw-data handle)
    (%draw-data-add-field-3d-triangle-list-primitive
     draw-data handle object-id group
     (when model-matrix (mcopy-mat4-to-single-float model-matrix))
     texture color field-data vertices)))

(defun scene-add-field-3d-triangle-list-flat
    (scene group texture color field-data vertices
     &optional (object-id 0))
  "Retained-mode function, adds a 3d scalar field triangle list
to the draw-lists, returns no values. Vertices are supplied as
a flat list of x, y, z, u and v components, where u and v are
polynomial evaluation coordinates. Texture supplies the field
color map. Dispatches actual work to the render thread.
To delete the triangle list, delete the entire group."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type sequence vertices))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (declare (type field-data field-data))
  (setq color (canonicalize-color color))
  (rm-dispatch-to-render-thread (scene draw-data)
    (%draw-data-add-field-3d-triangle-list
     draw-data object-id group texture color field-data vertices)))

(defun scene-draw-field-3d-triangle-list-flat
    (scene group texture color field-data vertices
     &optional (object-id 0))
  "Immediate-mode function, draws a 3d scalar field triangle list,
returns no values. Vertices are supplied as a flat list of
x, y, z, u and v components, where u and v are polynomial
evaluation coordinates. Texture supplies the field color map.
Performs work in the current thread, which should be the render
thread. Effects last only for the current frame."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type sequence vertices))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (declare (type field-data field-data))
  (let ((draw-data (im-draw-data scene)))
    (%draw-data-draw-field-3d-triangle-list
     draw-data object-id group texture
     (canonicalize-color color) field-data vertices)))

;; textured-3d-triangle-strip-flat
#+NIL
(defun scene-add-textured-3d-triangle-strip-primitive-flat (scene group model-matrix texture color vertices &optional (object-id 0))
  "Retained-mode function, returns a handle for a textured 3d triangle strip primitive.  Displays with flat shading.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be an atom, possibly nil (meaning not associated with a group), model-matrix must either be a 3dm:mat4 or nil (nil effectively means identity),  texture should be a texture such as return from make-vulkan-texture, color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer, vertices should be of the form (list x0 y0 z0 u0 v0 x1 y1 z1 u1 v1 ... xn yn zn un vn) where the x, y and z's represent a vertex of the polygon and must be real numbers.  u and v are the normalized texture coordinates of that vertex, and must be real numbers between zero and one.  There must be at least three x, y, z, u and v quints in vertices.  Dispatches actual work to render thread.  To delete the triangle strip, you must delete the primitive using the handle or delete the entire group, if any."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type sequence vertices))
  (declare (type (or 3dm.f::mat4 3dm.d::mat4 3dm.rat::mat4 null) model-matrix))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type atom group))
  (setq color (canonicalize-color color))
  (rm-dispatch-to-render-thread-with-handle (scene draw-data handle)
    (%draw-data-add-textured-3d-triangle-strip-primitive draw-data handle object-id group (when model-matrix (mcopy-mat4-to-single-float model-matrix)) texture color vertices)))

#+NIL
(defun scene-draw-textured-3d-triangle-strip-flat (scene group texture color vertices &optional (object-id 0))
  "Immediate-mode function, draws a textured 3d triangle strip, returns no values.  Displays with flat shading.  Required arguments: scene must be of type krma-essential-scene-mixin, group must be a non-null atom, color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer, vertices should be of the form (list x0 y0 z0 u0 v0 x1 y1 z1 u1 v1 ... xn yn zn un vn) where the x, y and z's represent a vertex of the polygon and must be real numbers.  u and v are the normalized texture coordinates of that vertex, and must be real numbers between zero and one.  There must be at least three x, y, z, u and v quints in vertices.  Performs work in current thread, which should be the render thread.  Effects of this function only last for the current frame."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type sequence vertices))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (let ((draw-data (im-draw-data scene)))
    (declare (type immediate-mode-draw-data draw-data))
    (let ((draw-list (draw-data-3d-triangle-strip-draw-list draw-data)))
      ;; we add the primitive/cmd without a handle:
      (%draw-list-add-textured-3d-triangle-strip
       draw-list object-id group nil texture (canonicalize-color color) vertices))))

(defun scene-add-filled-sphere-primitive-diffuse
    (scene group model-matrix color origin-x origin-y origin-z radius material
     resolution &optional (object-id 0))
  "Retained-mode function, returns a handle for a filled sphere primitive.  Displays with diffuse shading.  scene must be of the type krma-essential-scene-mixin, group must be an atom, possibly nil (meaning not associated with a group), model-matrix must either be a 3dm:mat4 or nil (nil effectively means identity),  color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer, origin-z, origin-y and origin-z must be real numbers, radius must be a positive real number, light-position should either be nil or a 3dm:vec3, resolution should be a positive integer and defaults to 64.  Dispatches actual work to render thread.  To delete the sphere, you must delete the primitive using the handle or delete the entire group, if any."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type real origin-x origin-y origin-z))
  (declare (type (integer 2 #.most-positive-fixnum) resolution))
  (declare (type (or 3dm.f::mat4 3dm.d::mat4 3dm.rat::mat4 null) model-matrix))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type atom group))
  (declare (type (or null material-mixin) material))
  (setq origin-x (coerce origin-x 'double-float))
  (setq origin-y (coerce origin-y 'double-float))
  (setq origin-z (coerce origin-z 'double-float))
  (setq radius (coerce radius 'double-float))
  (setq color (canonicalize-color color))
  (rm-dispatch-to-render-thread-with-handle (scene draw-data handle)
    (%draw-data-add-filled-sphere-primitive
     draw-data handle object-id group (when model-matrix (mcopy-mat4-to-single-float model-matrix)) color origin-x origin-y origin-z radius resolution material)))

(defun scene-add-textured-sphere-primitive-diffuse
    (scene group model-matrix texture color origin-x origin-y origin-z radius material
     resolution &optional (object-id 0))
  
  (declare (type krma-essential-scene-mixin scene))
  (declare (type texture-image texture))
  (declare (type real origin-x origin-y origin-z))
  (declare (type (integer 2 #.most-positive-fixnum) resolution))
  (declare (type (or 3dm.f::mat4 3dm.d::mat4 3dm.rat::mat4 null) model-matrix))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type atom group))
  (declare (type (or null material-mixin) material))
  (setq origin-x (coerce origin-x 'double-float))
  (setq origin-y (coerce origin-y 'double-float))
  (setq origin-z (coerce origin-z 'double-float))
  (setq radius (coerce radius 'double-float))
  (setq color (canonicalize-color color))
  (rm-dispatch-to-render-thread-with-handle (scene draw-data handle)
    (%draw-data-add-textured-sphere-primitive
     draw-data handle object-id group (when model-matrix (mcopy-mat4-to-single-float model-matrix)) texture color origin-x origin-y origin-z radius resolution material)))

(defun scene-add-filled-ellipsoid-primitive-diffuse
    (scene group model-matrix color origin-x origin-y origin-z a b c material
     resolution &optional (object-id 0))
  "Retained-mode function, returns a handle for a filled sphere primitive.  Displays with diffuse shading.  scene must be of the type krma-essential-scene-mixin, group must be an atom, possibly nil (meaning not associated with a group), model-matrix must either be a 3dm:mat4 or nil (nil effectively means identity),  color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer, origin-z, origin-y and origin-z must be real numbers, radius must be a positive real number, light-position should either be nil or a 3dm:vec3, resolution should be a positive integer and defaults to 64.  Dispatches actual work to render thread.  To delete the sphere, you must delete the primitive using the handle or delete the entire group, if any."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type real origin-x origin-y origin-z))
  (declare (type (integer 2 #.most-positive-fixnum) resolution))
  (declare (type (or 3dm.f::mat4 3dm.d::mat4 3dm.rat::mat4 null) model-matrix))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type atom group))
  (declare (type (or null material-mixin) material))
  (setq origin-x (coerce origin-x 'double-float))
  (setq origin-y (coerce origin-y 'double-float))
  (setq origin-z (coerce origin-z 'double-float))
  (setq a (coerce a 'double-float))
  (setq b (coerce b 'double-float))
  (setq c (coerce c 'double-float))
  (setq color (canonicalize-color color))
  (rm-dispatch-to-render-thread-with-handle (scene draw-data handle)
    (%draw-data-add-filled-ellipsoid-primitive
     draw-data handle object-id group (when model-matrix (mcopy-mat4-to-single-float model-matrix)) color origin-x origin-y origin-z a b c resolution material)))

(defun scene-add-filled-sphere-diffuse (scene group color origin-x origin-y origin-z radius resolution &optional (object-id 0))
  "Retained-mode function, adds a filled sphere to the draw-lists, returns no values.  Displays with diffuse shading.  scene must be of the type krma-essential-scene-mixin, group must be a non-null atom,  color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer, origin-z, origin-y and origin-z must be real numbers, radius must be a positive real number,  resolution should be a positive integer and defaults to 64.  Dispatches actual work to render thread.  To delete the sphere, you must delete the entire group."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type real origin-x origin-y origin-z))
  (declare (type (integer 2 #.most-positive-fixnum) resolution))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (setq origin-x (coerce origin-x 'double-float))
  (setq origin-y (coerce origin-y 'double-float))
  (setq origin-z (coerce origin-z 'double-float))
  (setq radius (coerce radius 'double-float))
  (setq color (canonicalize-color color))
  (rm-dispatch-to-render-thread (scene draw-data)
    (%draw-data-add-filled-sphere
     draw-data object-id group color origin-x origin-y origin-z radius resolution)))

(defun scene-draw-filled-sphere-diffuse (scene group color origin-x origin-y origin-z radius resolution &optional (object-id 0))
  "Immediate-mode function, draws a filled sphere, returns no values.  Displays with diffuse shading.  scene must be of the type krma-essential-scene-mixin, group must be a non-null atom,  color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer, origin-z, origin-y and origin-z must be real numbers, radius must be a positive real number,  resolution should be a positive integer and defaults to 64.  Performs work in current thread, which should be the render thread.  Effects of this function only last for the current frame."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type real origin-x origin-y origin-z))
  (declare (type (integer 2 #.most-positive-fixnum) resolution))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (setq origin-x (coerce origin-x 'double-float))
  (setq origin-y (coerce origin-y 'double-float))
  (setq origin-z (coerce origin-z 'double-float))
  (setq radius (coerce radius 'double-float))
  (setq color (canonicalize-color color))
  (%draw-data-draw-filled-sphere (im-draw-data scene) object-id group color origin-x origin-y origin-z radius resolution))

;; 2d-text
(defun compute-text-coordinates (pos-x pos-y string glyph-table scale-w scale-h)
  (declare (optimize (speed 3) (safety 0) (debug 0)))
  (declare (type single-float pos-x pos-y scale-w scale-h))
  (declare (type string string))
  (declare (type hash-table glyph-table))
  (loop for i from 0 below (length string)
	with coords = nil
	with glyph = nil
	with dx = 0.0f0
	with x0
	with y0
	with x1
	with y1
	with u0
	with v0
	with u1
	with v1
	with width
	with height
	do (setf glyph (gethash (char string i) glyph-table))
	when (and glyph (not (eq (3b-bmfont-common:glyph-id glyph) 32))) ;; hack to deal with #\space artifact
	  do
	     (setq width (float (3b-bmfont:glyph-width glyph) 1.0f0))
	     (setq height (float (3b-bmfont:glyph-height glyph) 1.0f0))
	     (setq u0 (/ (float (3b-bmfont:glyph-x glyph) 1.0f0) scale-w))
	     (setq v0 (/ (float (3b-bmfont:glyph-y glyph) 1.0f0) scale-h))
	     (setq u1 (+ u0 (/ width scale-w)))
	     (setq v1 (+ v0 (/ height scale-h)))
	     (setq x0 (+ pos-x (3b-bmfont:glyph-xoffset glyph)))
	     (setq y0 (+ pos-y (3b-bmfont:glyph-yoffset glyph)))
	     (setq x1 (+ x0 width))
	     (setq y1 (+ y0 height))

	     (push (+ x0 (cl:the single-float dx)) coords)
	     (push y0 coords)
	     (push u0 coords)
	     (push v0 coords)
	     (push (+ x1 (cl:the single-float dx)) coords)
	     (push y1 coords)
	     (push u1 coords)
	     (push v1 coords)
	     
	when glyph
	  do (incf (cl:the single-float dx) (float (3b-bmfont:glyph-xadvance glyph) 1.0f0))
	finally (return (nreverse coords))))

(defun scene-add-text-primitive (scene group model-matrix font color pos-x pos-y string &optional (object-id 0) (elevation 0))
  "Retained-mode function, renders and returns a handle for a text primitive.  scene must be of the type krma-essential-scene-mixin, group must be an atom, possibly nil (meaning not associated with a group), model-matrix must either be a 3dm:mat4 or nil (nil effectively means identity), font is a font object as returned by vulkan-make-font, color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer, pos-x and pos-y represent the top left corner of the text and must be real numbers, string is the string you wish to render.  Dispatches actual work to render thread.  To delete the text, you must delete the primitive using the handle or delete the entire group, if any."
  (declare (type real pos-x pos-y))
  (declare (type string string))
  (declare (type (or 3dm.f::mat4 3dm.d::mat4 3dm.rat::mat4 null) model-matrix))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type atom group))
  (unless (string= string "")
    (let ((data (font-data font)))
      (declare (type 3b-bmfont-common:bmfont data))
      (let* ((glyph-table (slot-value data '3b-bmfont-common::chars))
	     (scale-w (float (3b-bmfont-common:scale-w data) 1.0f0))
	     (scale-h (float (3b-bmfont-common:scale-h data) 1.0f0))
	     (pos-x (clampf pos-x))
	     (pos-y (clampf pos-y))
	     (color (canonicalize-color color))
	     (vertices (compute-text-coordinates pos-x pos-y string glyph-table scale-w scale-h))
	     (elevation (clampf elevation)))
	(when vertices
	  (rm-dispatch-to-render-thread-with-handle (scene draw-data handle)
	    (%draw-data-add-text-quad-list-primitive draw-data handle object-id group
						     (when model-matrix (mcopy-mat4-to-single-float model-matrix))
						     font color elevation
						     vertices)))))))



(defun scene-add-text (scene group font color pos-x pos-y string &optional (object-id 0) (elevation 0))
  "Retained-mode function, adds text to the draw lists, returns no values.  scene must be of the type krma-essential-scene-mixin, group must be a non-null atom, font is a font object as returned by vulkan-make-font, color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer, pos-x and pos-y represent the top left corner of the text and must be real numbers, string is the string you wish to render.  Dispatches actual work to render thread.  To delete the text, you must delete the entire group."
  (declare (type real pos-x pos-y))
  (declare (type string string))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (unless (string= string "")
    (let ((data (font-data font)))
      (declare (type 3b-bmfont-common:bmfont data))
      (let* ((glyph-table (slot-value data '3b-bmfont-common::chars))
	     (scale-w (float (3b-bmfont-common:scale-w data) 1.0f0))
	     (scale-h (float (3b-bmfont-common:scale-h data) 1.0f0))
	     (pos-x (clampf pos-x))
	     (pos-y (clampf pos-y))
	     (color (canonicalize-color color))
	     (vertices (compute-text-coordinates pos-x pos-y string glyph-table scale-w scale-h))
	     (elevation (clampf elevation)))
	(when vertices
	  (rm-dispatch-to-render-thread (scene draw-data)
	    (%draw-data-add-text-quad-list draw-data object-id group font color elevation vertices)))))))


  

(defun scene-draw-text (scene group font color pos-x pos-y string &optional (object-id 0) (elevation 0))
  "Retained-mode function, draws text, returns no values.  scene must be of the type krma-essential-scene-mixin, group must be a non-null atom, font is a font object as returned by vulkan-make-font, color can either be a 4 component vector who's elements are real numbers between zero and one, or a 32 bit unsigned integer, pos-x and pos-y represent the top left corner of the text and must be real numbers, string is the string you wish to render.  Performs work in current thread, which should be the render thread.  Effects of this function only last for the current frame."
  (declare (type real pos-x pos-y))
  (declare (type string string))
  (declare (type (unsigned-byte 32) object-id))
  (declare (type (and atom t) group))
  (let ((data (font-data font)))
    (declare (type 3b-bmfont-common:bmfont data))
    (let* ((glyph-table (slot-value data '3b-bmfont-common::chars))
           (scale-w (float (3b-bmfont-common:scale-w data) 1.0f0))
           (scale-h (float (3b-bmfont-common:scale-h data) 1.0f0))
	   (pos-x (clampf pos-x))
	   (pos-y (clampf pos-y))
           (vertices (compute-text-coordinates pos-x pos-y string glyph-table scale-w scale-h)))
      (setq elevation (clampf elevation))
      (when vertices
	(%draw-data-draw-text-quad-list (im-draw-data scene) object-id group font (canonicalize-color color) elevation vertices)))))


(declaim (inline %primitive-set-color-1))
(defun %primitive-set-color-1 (ht handle ub32-color)
  (let ((cmd (gethash handle ht)))
    (if (listp cmd)
        (warn "while in %primitive-set-color-1 ...could not find primitive ~S to set color." handle)
        (setf (cmd-color-override cmd) ub32-color))
    (values)))

(defun primitive-set-color-1 (draw-data handle color)
  "Retained-mode function.  Returns no values.  Sets the color override of the primitive, normally renderer uses the vertex color.  Performs work in current thread, which should be the render thread."
  (declare (type retained-mode-draw-data draw-data))
  (let ((ht (rm-draw-data-handle-hash-table draw-data)))
    (%primitive-set-color-1 ht handle (canonicalize-color color))))

;; need to be able to modify existing primitives
(defun primitive-set-color (scene handle color)
  "Retained-mode function. Returns no values.  To be run in a thread outside of the render thread.  Sets the color override of the primitive, normally renderer uses the vertex color.  To be run in a thread outside of the render thread.  Dispatches actual work to render thread."
  (declare (type krma-essential-scene-mixin scene))
  (let ((draw-data (rm-draw-data scene)))
    (when color
      (setq color (canonicalize-color color)))
    (let ((dd0 (svref draw-data 0))
          (dd1 (svref draw-data 1)))
      (declare (type retained-mode-draw-data dd0 dd1))
      (let ((ht0 (rm-draw-data-handle-hash-table dd0))
            (ht1 (rm-draw-data-handle-hash-table dd1))
            (wq0 (draw-data-work-queue dd0))
            (wq1 (draw-data-work-queue dd1)))
        (lparallel.queue:push-queue #'(lambda () (%primitive-set-color-1 ht0 handle color)) wq0)
        (lparallel.queue:push-queue #'(lambda () (%primitive-set-color-1 ht1 handle color)) wq1)
        (values)))))



(declaim (inline %primitive-set-transform-1))
(defun %primitive-set-transform-1 (ht handle matrix)
  (let ((cmd (gethash handle ht)))
    (if (listp cmd)
        (warn "while in %primitive-set-transform-1 ...could not find primitive to set transform ~S." handle)
        (setf (cmd-model-mtx cmd) (when matrix (mcopy-mat4-to-single-float matrix))))
    (values)))

(defun primitive-set-transform-1 (draw-data handle matrix)
  "Retained-mode function.  Returns no values.  Sets the model-matrix of the primitive, renderer composes the primitive model matrix with the group model matrix.  Performs work in current thread, which should be the render thread."
  (declare (type retained-mode-draw-data draw-data))
  (let ((ht (rm-draw-data-handle-hash-table draw-data)))
    (%primitive-set-transform-1 ht handle matrix)))

;; replaces model-mtx in cmd by this matrix
(defun primitive-set-transform (scene handle matrix)
  "Retained-mode function.  Sets the model-matrix of the primitive, renderer composes the primitive model matrix with the group model matrix.  To be run in a thread outside of the render thread.  Dispatches actual work to render thread."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type (or 3dm.rat:mat4 3dm.d:mat4 3dm.f:mat4 null) matrix))
  (let ((draw-data (rm-draw-data scene)))
    (let ((dd0 (svref draw-data 0))
          (dd1 (svref draw-data 1)))
      (declare (type retained-mode-draw-data dd0 dd1))
      (let ((ht0 (rm-draw-data-handle-hash-table dd0))
            (ht1 (rm-draw-data-handle-hash-table dd1))
            (wq0 (draw-data-work-queue dd0))
            (wq1 (draw-data-work-queue dd1)))
        (lparallel.queue:push-queue #'(lambda () (%primitive-set-transform-1 ht0 handle matrix)) wq0)
        (lparallel.queue:push-queue #'(lambda () (%primitive-set-transform-1 ht1 handle matrix)) wq1)
        (values)))))

(declaim (inline %primitive-apply-transform-1))
(defun %primitive-apply-transform-1 (ht handle matrix)
  (let ((cmd (gethash handle ht)))
    (if (listp cmd)
        (warn "while in %primitive-apple-transform-1 ...could not find primitive to apply transform ~S." handle)
        (let ((existing (cmd-model-mtx cmd)))
          (if existing
              (setf (cmd-model-mtx cmd) (3dm::binary-m*-mat4-mat4-to-single-float-mat4 matrix existing))
              (setf (cmd-model-mtx cmd) (mcopy-mat4-to-single-float matrix)))))
    (values)))

(defun primitive-apply-transform-1 (draw-data handle matrix)
  "Retained-mode function.  Returns no values.  Applies the matrix to the existing model-matrix of the primitive, renderer composes the primitive model matrix with the group model matrix.  Performs work in current thread, which should be the render thread."
  (declare (type retained-mode-draw-data draw-data))
  (declare (type mat4 matrix))
  (let ((ht (rm-draw-data-handle-hash-table draw-data)))
    (%primitive-apply-transform-1 ht handle matrix)))

;; multiplies new matrix against old matrix and replaces model-mtx in cmd
(defun primitive-apply-transform (scene handle matrix)
  "Retained-mode function.  Returns no values.  Applies the matrix to the existing model-matrix of the primitive, renderer composes the primitive model matrix with the group model matrix.  To be run in a thread outside of the render thread.  Dispatches actual work to render thread."
  (declare (type krma-essential-scene-mixin scene))
  (declare (type mat4 matrix))
  (let ((draw-data (rm-draw-data scene)))
    (let ((dd0 (svref draw-data 0))
          (dd1 (svref draw-data 1)))
      (declare (type retained-mode-draw-data dd0 dd1))
      (let ((ht0 (rm-draw-data-handle-hash-table dd0))
            (ht1 (rm-draw-data-handle-hash-table dd1))
            (wq0 (draw-data-work-queue dd0))
            (wq1 (draw-data-work-queue dd1)))
        (lparallel.queue:push-queue #'(lambda () (%primitive-apply-transform-1 ht0 handle matrix)) wq0)
        (lparallel.queue:push-queue #'(lambda () (%primitive-apply-transform-1 ht1 handle matrix)) wq1)
        (values)))))

(declaim (inline %primitive-set-line-thickness-1))
(defun %primitive-set-line-thickness-1 (ht handle sf-thickness)
  (declare (type single-float sf-thickness))
  (let ((cmd (gethash handle ht)))
    (if (listp cmd)
        (warn "while in %primitive-set-line-thickness-1 ...could not find primitive to update line thickness ~S."
              handle)
        (setf (cmd-line-thickness cmd) sf-thickness))
    (values)))

(defun primitive-set-line-thickness-1 (draw-data handle thickness)
  (declare (type retained-mode-draw-data draw-data))
  (let ((ht (rm-draw-data-handle-hash-table draw-data)))
    (%primitive-set-line-thickness-1 ht handle (clampf thickness))))

(defun primitive-set-line-thickness (scene handle thickness)
  (declare (type krma-essential-scene-mixin scene))
  (declare (type real thickness))
  (setq thickness (clampf thickness))
  (let ((draw-data (rm-draw-data scene)))
    (let ((dd0 (svref draw-data 0))
          (dd1 (svref draw-data 1)))
      (declare (type retained-mode-draw-data dd0 dd1))
      (let ((ht0 (rm-draw-data-handle-hash-table dd0))
            (ht1 (rm-draw-data-handle-hash-table dd1))
            (wq0 (draw-data-work-queue dd0))
            (wq1 (draw-data-work-queue dd1)))
        (lparallel.queue:push-queue #'(lambda () (%primitive-set-line-thickness-1 ht0 handle thickness)) wq0)
        (lparallel.queue:push-queue #'(lambda () (%primitive-set-line-thickness-1 ht1 handle thickness)) wq1)
        (values)))))


(defun %delete-primitive-1 (ht handle)
  (handler-case
      (let ((cmd (gethash handle ht)))
        (if (listp cmd)
            (warn "while in %delete-primitive-1 ...could not find primitive to delete ~S" handle)
	    (progn (setf (cmd-deleted? cmd) t)
		   (remhash handle ht)
		   (let* ((draw-list (cmd-draw-list cmd)))
		     (when (draw-list-num-deleted draw-list)
		       (incf (car (draw-list-num-deleted draw-list)))))))
	(values))
    (error (c)
      (warn (concatenate 'string "while in %delete-primitive-1 ..." (princ-to-string c)))
      (values))))

(defun delete-primitive-1 (draw-data handle)
  (let ((ht (rm-draw-data-handle-hash-table draw-data)))
    (%delete-primitive-1 ht handle)))

(defun delete-primitives (scene list-of-handles)
  (declare (type krma-essential-scene-mixin scene))
  (let ((draw-data (rm-draw-data scene)))
    (let ((dd0 (svref draw-data 0))
          (dd1 (svref draw-data 1)))
      (declare (type retained-mode-draw-data dd0 dd1))
      (let ((wq0 (draw-data-work-queue dd0))
            (wq1 (draw-data-work-queue dd1))
            (ht0 (rm-draw-data-handle-hash-table dd0))
            (ht1 (rm-draw-data-handle-hash-table dd1)))
        (lparallel.queue:push-queue
	 #'(lambda ()
	     (loop for handle in list-of-handles
		  do (%delete-primitive-1 ht0 handle)))
         wq0)
        (lparallel.queue:push-queue
	 #'(lambda ()
	     (loop for handle in list-of-handles
		do (%delete-primitive-1 ht1 handle)))
         wq1)))))

(defun delete-primitive (scene handle)
  (declare (type krma-essential-scene-mixin scene))
  (delete-primitives scene (list handle)))

(defun delete-groups-1 (draw-data list-of-groups &optional (totally-expunge? t))
  (declare (type retained-mode-draw-data draw-data))
  (let ((handle-ht (rm-draw-data-handle-hash-table draw-data)))
    (handler-case
	(progn
          (flet ((free-group-draw-lists (ht)
		   (unless ht
		     (warn "ht is null"))

		   (let ((new-ht (make-hash-table :test #'equal)))

		     (maphash
		      #'(lambda (key draw-list)
			  (if (find (car key) list-of-groups)
			      (do ((dl draw-list (draw-list-prev dl)))
				  ((null dl))
				(let ((im (draw-list-index-memory dl))
				      (vm (draw-list-vertex-memory dl)))
				  (when im
				    (release-memory im))
				  (when vm
				    (release-memory vm))))
			      (setf (gethash key new-ht) draw-list)))
		      ht)

		     new-ht))

		 (delete-primitives-with-groups (draw-list)
		   (let ((cmd-vector (draw-list-cmd-vector draw-list)))
		     (when cmd-vector
		       (loop for cmd across cmd-vector
			     when (find (cmd-group cmd) list-of-groups)
			       do (setf (cmd-deleted? cmd) t)
				  (when (cmd-handle cmd)
				    (remhash (cmd-handle cmd) handle-ht))
				  (when (draw-list-num-deleted draw-list)
				    (incf (car (draw-list-num-deleted draw-list)))))))))

            (with-slots (2d-point-list-draw-list-table
			 2d-line-list-draw-list-table
			 2d-triangle-list-draw-list-table
			 2d-triangle-list-draw-list-for-text-table

			 3d-point-list-draw-list-table
			 3d-line-list-draw-list-table
			 3d-triangle-list-draw-list-table
			 3d-triangle-list-with-normals-draw-list-table
			 ;;
			 2d-line-strip-draw-list
			 2d-triangle-strip-draw-list
			 2d-instanced-line-draw-list
			 fg-3d-instanced-line-draw-list
		       
			 3d-line-strip-draw-list
			 3d-triangle-strip-draw-list
			 3d-instanced-tube-draw-list
			 3d-triangle-strip-with-normals-draw-list

			 2d-point-list-draw-list
			 2d-line-list-draw-list
			 2d-triangle-list-draw-list
			 2d-triangle-list-draw-list-for-text
		       
			 3d-point-list-draw-list
			 3d-line-list-draw-list
			 3d-triangle-list-draw-list
			 3d-triangle-list-with-normals-draw-list

			 2d-field-triangle-list-draw-list-table
			 3d-field-triangle-list-draw-list-table

			 dpy)
		draw-data

	      ;; I don't like these brute force searches, but it can't be any slower than a render!

	      ;; having a problem, perhaps specific to ccl, where remhashing keys from hash tables
	      ;; is producing inconsistent graphical results, workaround: copy the hash tables
	      ;; instead minus the groups

              (setf 2d-point-list-draw-list-table (free-group-draw-lists 2d-point-list-draw-list-table))
              (setf 2d-line-list-draw-list-table (free-group-draw-lists 2d-line-list-draw-list-table))
              (setf 2d-triangle-list-draw-list-table (free-group-draw-lists 2d-triangle-list-draw-list-table))
              (setf 2d-triangle-list-draw-list-for-text-table (free-group-draw-lists 2d-triangle-list-draw-list-for-text-table))

              (setf 3d-point-list-draw-list-table (free-group-draw-lists 3d-point-list-draw-list-table))
              (setf 3d-line-list-draw-list-table (free-group-draw-lists 3d-line-list-draw-list-table))
              (setf 3d-triangle-list-draw-list-table (free-group-draw-lists 3d-triangle-list-draw-list-table))
              (setf 3d-triangle-list-with-normals-draw-list-table
		    (free-group-draw-lists 3d-triangle-list-with-normals-draw-list-table))

	      (setf 2d-field-triangle-list-draw-list-table
		    (free-group-draw-lists 2d-field-triangle-list-draw-list-table))
	    
	      (setf 3d-field-triangle-list-draw-list-table
		    (free-group-draw-lists 3d-field-triangle-list-draw-list-table))

	      ;;(setf 2d-triangle-list-draw-list-table (make-hash-table :test #'equalp))

	      (delete-primitives-with-groups 2d-line-strip-draw-list)
              (delete-primitives-with-groups 2d-triangle-strip-draw-list)
	      (delete-primitives-with-groups 2d-instanced-line-draw-list)
	      (delete-primitives-with-groups fg-3d-instanced-line-draw-list)
	    
              (delete-primitives-with-groups 3d-line-strip-draw-list)
              (delete-primitives-with-groups 3d-triangle-strip-draw-list)
	      (delete-primitives-with-groups 3d-instanced-tube-draw-list)
              (delete-primitives-with-groups 3d-triangle-strip-with-normals-draw-list)
	    
              (delete-primitives-with-groups 2d-point-list-draw-list)
              (delete-primitives-with-groups 2d-line-list-draw-list)
              (delete-primitives-with-groups 2d-triangle-list-draw-list)
              (delete-primitives-with-groups 2d-triangle-list-draw-list-for-text)
	    
              (delete-primitives-with-groups 3d-point-list-draw-list)
              (delete-primitives-with-groups 3d-line-list-draw-list)
              (delete-primitives-with-groups 3d-triangle-list-draw-list)
              (delete-primitives-with-groups 3d-triangle-list-with-normals-draw-list))

	    (when totally-expunge?
	      (let ((groups (draw-data-group-hash-table draw-data)))
		(unless groups
		  (warn "groups is null"))
		(mapcar #'(lambda (group)
			    (remhash group groups))
			list-of-groups)))))
      (error (c)
	(warn (concatenate 'string "while in delete-groups-1 ..." (princ-to-string c)))))))

(defun scene-display (scene)
  (krma::draw-data-dpy (elt (krma::rm-draw-data scene) 0)))

(defun add-thing-to-scene (thing &optional (scene (default-scene)))
  (setf (krma::node-children scene) (fset:with (krma::node-children scene) thing)))

(defun remove-thing-from-scene (thing &optional (scene (default-scene)))
  (setf (krma::node-children scene) (fset:less (krma::node-children scene) thing)))
  

(defun erase-everything-3d (scene)
  (let ((scene-objects (fset:convert 'list (krma::node-children scene))))
    (loop for obj in scene-objects
	  unless (typep obj 'clui::window-mixin)
	    do (setf (krma::node-children scene) (fset:less (krma::node-children scene) obj))))
  (flet ((erase-rm-draw-data (dd)
	   (with-slots (;;2d-line-strip-draw-list
			;;2d-triangle-strip-draw-list
			;;2d-instanced-line-draw-list
			;;fg-3d-instanced-line-draw-list
			
			3d-line-strip-draw-list
			3d-triangle-strip-draw-list
			3d-instanced-tube-draw-list
			3d-triangle-strip-with-normals-draw-list
			
			;;2d-point-list-draw-list
			;;2d-line-list-draw-list
			;;2d-triangle-list-draw-list
			;;2d-triangle-list-draw-list-for-text
			
			3d-point-list-draw-list
			3d-line-list-draw-list
			3d-triangle-list-draw-list
			3d-triangle-list-with-normals-draw-list) dd
	     (let ((draw-lists (list ;;2d-line-strip-draw-list
				     ;;2d-triangle-strip-draw-list
				     ;;2d-instanced-line-draw-list
				     ;;fg-3d-instanced-line-draw-list
				     
				     3d-line-strip-draw-list
				     3d-triangle-strip-draw-list
				     3d-instanced-tube-draw-list
				     3d-triangle-strip-with-normals-draw-list
				     
				     ;;2d-point-list-draw-list
				     ;;2d-line-list-draw-list
				     ;;2d-triangle-list-draw-list
				     ;;2d-triangle-list-draw-list-for-text
				     
				     3d-point-list-draw-list
				     3d-line-list-draw-list
				     3d-triangle-list-draw-list
				     3d-triangle-list-with-normals-draw-list)))
	       (mapcar #'(lambda (dl)
			   (let ((cv (krma::draw-list-cmd-vector dl)))
			     (when cv
			       (setf (fill-pointer cv) 0))))
		       draw-lists)))
	   (let ((ght (krma::rm-draw-data-group-hash-table dd)))
	     (let ((r '()))
	       (maphash (lambda (k v) (declare (ignore v)) (push k r)) ght) 
	       (krma::delete-groups-1 dd r)
	       (clrhash ght)))
	   (let ((pht (krma::rm-draw-data-handle-hash-table dd)))
	     (clrhash pht))))
    (let ((a (slot-value scene 'krma::rm-draw-data)))
      (erase-rm-draw-data (elt a 0))
      (erase-rm-draw-data (elt a 1)))))

(defun erase-everything (scene)
  (setf (krma::node-children scene) (fset::set))
  (flet ((erase-rm-draw-data (dd)
	   (with-slots (2d-line-strip-draw-list
			2d-triangle-strip-draw-list
			2d-instanced-line-draw-list
			fg-3d-instanced-line-draw-list
			
			3d-line-strip-draw-list
			3d-triangle-strip-draw-list
			3d-instanced-tube-draw-list
			3d-triangle-strip-with-normals-draw-list
			
			2d-point-list-draw-list
			2d-line-list-draw-list
			2d-triangle-list-draw-list
			2d-triangle-list-draw-list-for-text
			
			3d-point-list-draw-list
			3d-line-list-draw-list
			3d-triangle-list-draw-list
			3d-triangle-list-with-normals-draw-list) dd
	     (let ((draw-lists (list 2d-line-strip-draw-list
				     2d-triangle-strip-draw-list
				     2d-instanced-line-draw-list
				     fg-3d-instanced-line-draw-list
				     
				     3d-line-strip-draw-list
				     3d-triangle-strip-draw-list
				     3d-instanced-tube-draw-list
				     3d-triangle-strip-with-normals-draw-list
				     
				     2d-point-list-draw-list
				     2d-line-list-draw-list
				     2d-triangle-list-draw-list
				     2d-triangle-list-draw-list-for-text
				     
				     3d-point-list-draw-list
				     3d-line-list-draw-list
				     3d-triangle-list-draw-list
				     3d-triangle-list-with-normals-draw-list)))
	       (mapcar #'(lambda (dl)
			   (let ((cv (krma::draw-list-cmd-vector dl)))
			     (when cv
			       (setf (fill-pointer cv) 0))))
		       draw-lists)))
	   (let ((ght (krma::rm-draw-data-group-hash-table dd)))
	     (let ((r '()))
	       (maphash (lambda (k v) (declare (ignore v)) (push k r)) ght) 
	       (krma::delete-groups-1 dd r)
	       (clrhash ght)))
	   (let ((pht (krma::rm-draw-data-handle-hash-table dd)))
	     (clrhash pht))))
    (let ((a (slot-value scene 'krma::rm-draw-data)))
      (erase-rm-draw-data (elt a 0))
      (erase-rm-draw-data (elt a 1)))
    (let ((dpy (scene-display scene)))
      ;;(setf (KRMA::IMMEDIATE-MODE-WORK-FUNCTION-1 dpy) nil)
      ;;(setf (KRMA::IMMEDIATE-MODE-WORK-FUNCTION-2 dpy) nil)
      (setf (KRMA::IMMEDIATE-MODE-WORK-FUNCTION-3 dpy) nil)
      ;;(setf (KRMA::IMMEDIATE-MODE-WORK-FUNCTION-4 dpy) nil)
      ;;(setf (KRMA::IMMEDIATE-MODE-WORK-FUNCTION-5 dpy) nil)
      (setf (KRMA::IMMEDIATE-MODE-WORK-FUNCTION-6 dpy) nil)
      (krma::erase-immediate-mode-draw-data dpy scene))))

(defun %purge-im-groups-1 (draw-data)
  ;; call this function when finalizing a scene
  (declare (type immediate-mode-draw-data draw-data))
  (handler-case
      (progn
        (flet ((free-group-draw-lists (ht)
		 (unless ht
		   (warn "ht is null"))

		 (maphash
		  #'(lambda (key draw-list)
		      (declare (ignore key))
		      (do ((dl draw-list (draw-list-prev dl)))
			  ((null dl))
			(let ((im (draw-list-index-memory dl))
			      (vm (draw-list-vertex-memory dl)))
			  (when im
			    (release-memory im))
			  (when vm
			    (release-memory vm)))))
		  ht)

		 (clrhash ht)))

          (with-slots (2d-point-list-draw-list-table
                       2d-line-list-draw-list-table
                       2d-triangle-list-draw-list-table
                       2d-triangle-list-draw-list-for-text-table
                       3d-point-list-draw-list-table
                       3d-line-list-draw-list-table
                       3d-triangle-list-draw-list-table
                       3d-triangle-list-with-normals-draw-list-table
		       2d-field-triangle-list-draw-list-table
		       3d-field-triangle-list-draw-list-table
                       )
              draw-data

            (princ 'in-%purge-im-groups-1)
            (finish-output)

            ;; I don't like these brute force searches, but it can't be any slower than a render!

            (free-group-draw-lists 2d-point-list-draw-list-table)
            (free-group-draw-lists 2d-line-list-draw-list-table)
            (free-group-draw-lists 2d-triangle-list-draw-list-table)
            (free-group-draw-lists 2d-triangle-list-draw-list-for-text-table)
            (free-group-draw-lists 3d-point-list-draw-list-table)
            (free-group-draw-lists 3d-line-list-draw-list-table)
            (free-group-draw-lists 3d-triangle-list-draw-list-table)
            (free-group-draw-lists 3d-triangle-list-with-normals-draw-list-table)
	    (free-group-draw-lists 2d-field-triangle-list-draw-list-table)
	    (free-group-draw-lists 3d-field-triangle-list-draw-list-table))))

    (error (c)
      (warn (concatenate 'string "while in %purge-im-groups-1 ..." (princ-to-string c))))))

(defun delete-groups (scene list-of-groups &optional (totally-expunge? t))
  (declare (type krma-essential-scene-mixin scene))
  (rm-dispatch-to-render-thread (scene draw-data)
    (delete-groups-1 draw-data list-of-groups totally-expunge?)))

(defun delete-group (scene group &optional (totally-expunge? t))
  (declare (type (and atom t) group))
  (delete-groups scene (list group) totally-expunge?))

(declaim (inline %group-set-color-override-1))
(defun %group-set-color-override-1 (draw-data atom-group ub32-color)
  (let ((group (gethash atom-group (draw-data-group-hash-table draw-data))))
    (if group
        (setf (group-color-override group) ub32-color)
        (warn "while in %group-set-color-override-1 ...no group named ~S" atom-group))))

(defun group-set-color-override-1 (draw-data group color)
  (declare (type (and atom t) group))
  (%group-set-color-override-1 draw-data group (canonicalize-color color)))

(defun group-set-color-override (scene group color)
  (declare (type krma-essential-scene-mixin scene))
  (declare (type (and atom t) group))
  (setq color (canonicalize-color color))
  (rm-dispatch-to-render-thread (scene draw-data)
    (%group-set-color-override-1 draw-data group color)))

(declaim (inline %group-set-transform-1))
(defun %group-set-transform-1 (draw-data atom-group matrix)
  (let ((group (gethash atom-group (draw-data-group-hash-table draw-data))))
    (if group
        (setf (group-model-matrix group) matrix)
        (warn "while in %group-set-transform-1 ...no group named ~S" atom-group))))

(defun group-set-transform-1 (draw-data group matrix)
  (declare (type (or 3dm.f:mat4 3dm.d:mat4 3dm.rat:mat4 null) matrix))
  (declare (type (and atom t) group))
  (%group-set-transform-1 draw-data group matrix))

(defun group-set-transform (scene group matrix)
  (declare (type krma-essential-scene-mixin scene))
  (declare (type (or 3dm.f:mat4 3dm.d:mat4 3dm.rat:mat4 null) matrix))
  (declare (type (and atom t) group))
  (rm-dispatch-to-render-thread (scene draw-data)
    (%group-set-transform-1 draw-data group (mcopy-mat4-to-single-float matrix))))

(declaim (inline %group-apply-transform-1))
(defun %group-apply-transform-1 (draw-data atom-group matrix)
  (let ((group (gethash atom-group (draw-data-group-hash-table draw-data))))
    (if group
        (let ((existing (group-model-matrix group)))
          (if existing
              (setf (group-model-matrix group) (3dm::binary-m*-mat4-mat4-to-single-float-mat4 matrix existing))
              (setf (group-model-matrix group) (mcopy-mat4-to-single-float matrix))))
        (warn "while in %group-apply-transform-1 ...no group named ~S" atom-group))))

(defun group-apply-transform-1 (draw-data group matrix)
  (declare (type (or 3dm.f::mat4 3dm.d::mat4 3dm.rat::mat4 null) matrix))
  (declare (type (and atom t) group))
  (%group-apply-transform-1 draw-data group matrix))

(defun group-apply-transform (scene group matrix)
  (declare (type krma-essential-scene-mixin scene))
  (declare (type (or 3dm.f::mat4 3dm.d::mat4 3dm.rat::mat4 null) matrix))
  (declare (type (and atom t) group))
  (rm-dispatch-to-render-thread (scene draw-data)
    (%group-apply-transform-1 draw-data group matrix)))

(defun ensure-group-1 (draw-data group)
  (declare (type (and atom t) group))
  (let ((group-hash-table (draw-data-group-hash-table draw-data)))
    (or (gethash group group-hash-table)
        (setf (gethash group group-hash-table)
              (make-group group)))))

(defun scene-ensure-group (scene group)
  (declare (type (and atom t) group))
  (rm-dispatch-to-render-thread (scene draw-data)
    (let ((group-hash-table (rm-draw-data-group-hash-table draw-data)))
    (or (gethash group group-hash-table)
        (setf (gethash group group-hash-table)
              (make-group group))))))
    
  

(defun sort-2d-draw-lists (draw-data)
  (with-slots (2d-point-list-draw-list
	       2d-line-list-draw-list
	       2d-triangle-list-draw-list
	       2d-triangle-list-draw-list-for-text)
      draw-data
    (flet ((do-sort (draw-list)
	     (let ((cmds (draw-list-cmd-vector draw-list)))
	       (sort cmds #'(lambda (one two)
			      (let ((elevation1 (vec4 0 0 (cmd-elevation one) 1))
				    (group1 (cmd-group one))
				    (elevation2 (vec4 0 0 (cmd-elevation two) 1))
				    (group2 (cmd-group two)))
				;; need to find out why I commented these cmd-model-matrix thingys out:
				#+NIL
				(when (cmd-model-mtx one)
				  (setq elevation1 (m* (cmd-model-mtx one) elevation1)))
				#+NIL
				(when (cmd-model-mtx two)
				  (setq elevation2 (m* (cmd-model-mtx two) elevation2)))
				(when group1
				  (let ((g1 (gethash group1 (rm-draw-data-group-hash-table draw-data))))
				    (when g1
				      (let ((m1 (group-model-matrix g1)))
					(when m1
					  (setq elevation1 (m* m1 elevation1)))))))
				(when group2
				  (let ((g2 (gethash group2 (rm-draw-data-group-hash-table draw-data))))
				    (when g2
				      (let ((m2 (group-model-matrix g2)))
					(when m2
					  (setq elevation2 (m* m2 elevation2)))))))
				(< (vz (safe-euclid elevation1)) (vz (safe-euclid elevation2)))))))))
      
      (do-sort 2d-point-list-draw-list)
      (do-sort 2d-line-list-draw-list)
      (do-sort 2d-triangle-list-draw-list)
      (do-sort 2d-triangle-list-draw-list-for-text))))


