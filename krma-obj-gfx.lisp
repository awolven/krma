(in-package :krma-obj-gfx)

(defclass krma-obj-gfx-scene-mixin (krma::krma-essential-scene-mixin)
  ((obj->display-record-table
    :reader display-record-table
    :initform (make-hash-table :test #'eq :synchronized t :weakness :key))))

(defclass krma-obj-gfx-scene (krma-obj-gfx-scene-mixin)
  ())

(defstruct (display-record)
  (id nil)
  (groups nil)
  (primitives nil)
  (subordinates nil))

(defmacro with-standard-scene-update-block
    ((scene obj table display-record-var) &body body)
  (let ((obj-var (gensym "OBJECT"))
        (scn-var (gensym "SCENE"))
        (old-dr-var (gensym "OLD-DR"))
        (table-var (gensym "DRTABLE"))
        (supplied-table-var (gensym "SUPPLIED-TABLE"))
        (fn-var (gensym "LAMBDA"))
        (old-groups-var (gensym "OLD-GROUPS"))
        (old-handles-var (gensym "OLD-HANDLES"))
        (old-subs-var (gensym "OLD-SUBS")))
    `(let* ((,obj-var ,obj)
            (,scn-var ,scene)
            (,supplied-table-var ,table)
            (,table-var
             (or ,supplied-table-var
                 (display-record-table ,scn-var)))
            (,fn-var
             (lambda ()
               (block update
                 (let* ((,old-dr-var
                         (gethash ,obj-var ,table-var))
                        (,old-groups-var
                         (when ,old-dr-var
                           (display-record-groups ,old-dr-var)))
                        (,old-handles-var
                         (when ,old-dr-var
                           (display-record-primitives ,old-dr-var)))
                        (,old-subs-var
                         (when ,old-dr-var
                           (display-record-subordinates ,old-dr-var))))

                   (unless (and
                            (slot-exists-p
                             ,obj-var 'adhoc-scene-graph::visible?)
                            (slot-value
                             ,obj-var 'adhoc-scene-graph::visible?))
                     (when ,old-dr-var
                       (remhash ,obj-var ,table-var)
                       (scene-erase-internal ,scn-var ,old-dr-var)
                       (setf (display-record-groups ,old-dr-var) nil
                             (display-record-primitives ,old-dr-var) nil
                             (display-record-subordinates ,old-dr-var) nil))
                     (return-from update nil))

                   (let ((,display-record-var
                          (or ,old-dr-var
                              (make-display-record
                               :id (random (expt 2 32)))))
                         (,table ,table-var))

                     (when ,old-dr-var
                       (setf
                        (display-record-groups ,old-dr-var) nil
                        (display-record-primitives ,old-dr-var) nil
                        (display-record-subordinates ,old-dr-var) nil))

                     ,@body

                     (setf (gethash ,obj-var ,table-var)
                           ,display-record-var)

                     (when ,old-dr-var
		       (scene-erase-internal-3
			,scn-var
			(set-difference
			 ,old-groups-var
			 (display-record-groups ,display-record-var)
			 :test #'eql)
			,old-handles-var
			(set-difference
			 ,old-subs-var
			 (display-record-subordinates ,display-record-var)
			 :test #'eq)))

                     ,display-record-var))))))

       (if ,supplied-table-var
           (funcall ,fn-var)
           (sb-ext:with-locked-hash-table (,table-var)
             (funcall ,fn-var))))))

(defgeneric scene-update (scene obj &key table &allow-other-keys)
  (:documentation
   "scene-update's purpose is to add/replace retained-mode graphics
to the scene for a graphical object, or remove if object is not 
visible and there was an old version, or decline to draw if the
object is not visible and has never been drawn.

scene-update method responsibilites are (not necessarily in this order):
- to erase the current display record, if any.
- to replace or add or remove a display-record to/from the display
  record table and return the new display record or nil, if removed.
- to recursively call scene-update on subordinate objects as needed."))

(defun scene-erase-internal (scene dr)
  (when dr
    (let ((groups (display-record-groups dr))
          (handles (display-record-primitives dr))
          (subordinates (display-record-subordinates dr)))

      (setf (display-record-groups dr) nil
            (display-record-primitives dr) nil
            (display-record-subordinates dr) nil)

      (when handles
        (krma::delete-primitives scene handles))

      (when groups
        (krma::delete-groups scene groups))

      (loop for drec in subordinates
            when drec
              do (scene-erase-internal scene drec))))
  (values))

(defun scene-erase-internal-3 (scene groups handles subordinates)
  (when handles
    (krma::delete-primitives scene handles))
  (when groups
    (krma::delete-groups scene groups))
  (loop for dr in subordinates
	when dr
	do (scene-erase-internal scene dr))
  (values))


(defun scene-erase (scene object)
  (let ((table (gfx::display-record-table scene)))
    (sb-ext:with-locked-hash-table (table)
      (let ((dr (gethash object table)))
        (when dr
          (scene-erase-internal scene dr)))))
  (values))

(defmethod scene-update (scene obj &key table &allow-other-keys)
  (gfx::with-standard-scene-update-block (scene obj table dr)
    (gfx::scene-add-trivial scene obj dr)
    (setf (display-record-subordinates dr)
	  (loop for sub in (object-subordinates obj)
		collect (gfx::scene-update scene sub :table table)))))
    




(defgeneric scene-add-trivial (scene object display-record &key &allow-other-keys)
  (:method (scene object dr &key &allow-other-keys)
    (values)))
  





						



      
      




  
	
      
    
  



	  
	 
