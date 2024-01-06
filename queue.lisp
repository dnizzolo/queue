(defpackage #:queue
  (:documentation "FIFO queue in a vector.")
  (:use #:cl)
  (:local-nicknames (#:a #:alexandria))
  (:export
   #:queue
   #:queue-p
   #:make-queue
   #:copy-queue
   #:empty-p
   #:size
   #:capacity
   #:clear
   #:queue-in-bounds-p
   #:qref
   #:peek
   #:trim
   #:do-queue
   #:enqueue
   #:dequeue
   #:queue-size-limit-reached
   #:queue-size-limit-reached-queue
   #:queue-size-limit-reached-item
   #:invalid-queue-index-error
   #:invalid-queue-index-error-queue
   #:invalid-queue-index-error-index))

(in-package #:queue)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; Read-time variables.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *optimize-qualities*
    '(optimize (speed 3) (safety 1) (debug 1))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; Type definitions.

(deftype data () 't)
(deftype data-vector () 'simple-vector)
(deftype extension-factor () '(integer 2 256))
(deftype queue-index () '(or (eql -1) a:array-index))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; Structure definition.

(declaim (inline %make-queue
                 %data-vector
                 %extension-factor
                 %size
                 %head
                 %tail
                 %extendable-p
                 %queue-p))

(defstruct (queue (:conc-name #:%) (:constructor %make-queue)
                  (:predicate %queue-p) (:copier nil))
  (data-vector (make-array 256 :element-type 'data) :type data-vector)
  (extension-factor 2 :type extension-factor)
  (size 0 :type a:array-length)
  (head -1 :type queue-index)
  (tail -1 :type queue-index)
  (extendable-p t :type boolean))

(declaim (inline make-queue))
(declaim (ftype (function
                 (&optional a:array-length extension-factor boolean)
                 queue)
                make-queue))
(defun make-queue (&optional
                     (initial-capacity 256)
                     (extension-factor 2)
                     (extendable-p t))
  "Construct and return a queue that can hold INITIAL-CAPACITY items
without resizing, resizes if EXTENDABLE-P is not NIL and grows its
length by a factor of EXTENSION-FACTOR when it resizes."
  (declare #.*optimize-qualities*)
  (check-type initial-capacity (integer 1))
  (%make-queue
   :data-vector (make-array initial-capacity :element-type 'data)
   :extension-factor extension-factor
   :extendable-p extendable-p))

(declaim (inline queue-p))
(declaim (ftype (function (t) boolean) queue-p))
(defun queue-p (object)
  "Return true if OBJECT is a queue, and NIL otherwise."
  (declare #.*optimize-qualities*)
  (%queue-p object))

(declaim (inline size))
(declaim (ftype (function (queue) a:array-length) size))
(defun size (queue)
  "Return the number of items in QUEUE."
  (declare #.*optimize-qualities*)
  (%size queue))

(declaim (inline capacity))
(declaim (ftype (function (queue) a:array-length) capacity))
(defun capacity (queue)
  "Return the capacity of QUEUE."
  (declare #.*optimize-qualities*)
  (length (%data-vector queue)))

(declaim (inline copy-queue))
(declaim (ftype (function (queue) queue) copy-queue))
(defun copy-queue (queue)
  "Return a new queue with EQUAL data vector but not EQ."
  (declare #.*optimize-qualities*)
  (%make-queue
   :data-vector (copy-seq (%data-vector queue))
   :extension-factor (%extension-factor queue)
   :size (%size queue)
   :head (%head queue)
   :tail (%tail queue)
   :extendable-p (%extendable-p queue)))

(defmethod print-object ((object queue) stream)
  (print-unreadable-object (object stream :type t :identity t)
    (format stream "(~d)" (%size object))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; Introspection and maintenance.

(declaim (inline wrap-index))
(declaim (ftype (function (queue a:array-index) a:array-index) wrap-index))
(defun wrap-index (queue index)
  "Return the index in the data vector of QUEUE corresponding to
INDEX."
  (declare #.*optimize-qualities*)
  (mod (+ (%head queue) index) (capacity queue)))

(declaim (inline next-index))
(declaim (ftype (function (queue queue-index) a:array-index) next-index))
(defun next-index (queue index)
  "Return the successor index of INDEX in the data vector of QUEUE,
treating it as a circular buffer."
  (declare #.*optimize-qualities*)
  (mod (1+ index) (capacity queue)))

(declaim (inline empty-p))
(declaim (ftype (function (queue) boolean) empty-p))
(defun empty-p (queue)
  "Return true if QUEUE is empty, and NIL otherwise."
  (declare #.*optimize-qualities*)
  (zerop (%size queue)))

(declaim (inline clear))
(declaim (ftype (function (queue) (values)) clear))
(defun clear (queue)
  "Make QUEUE empty."
  (declare #.*optimize-qualities*)
  (dotimes (i (%size queue))
    (setf (qref queue i) nil))
  (setf (%head queue) -1
        (%tail queue) -1
        (%size queue) 0)
  (values))

(declaim (inline queue-in-bounds-p))
(declaim (ftype (function (queue t) boolean) queue-in-bounds-p))
(defun queue-in-bounds-p (queue index)
  "Return T if INDEX is in bounds for QUEUE, NIL otherwise."
  (declare #.*optimize-qualities*)
  (and (integerp index) (< -1 index (%size queue))))

(declaim (ftype (function (queue t) data) qref))
(defun qref (queue index)
  "Return the item at position INDEX in QUEUE. If INDEX is not valid, an
error in signalled."
  (declare #.*optimize-qualities*)
  (if (queue-in-bounds-p queue index)
      (svref (%data-vector queue) (wrap-index queue index))
      (error 'invalid-queue-index-error :queue queue :index index)))

(defun (setf qref) (value queue index)
  "Set the item of QUEUE at INDEX to VALUE. If INDEX is not valid, an
error is signalled."
  (declare (type data value)
           (type queue queue)
           (type a:array-index index))
  (declare #.*optimize-qualities*)
  (if (queue-in-bounds-p queue index)
      (setf (svref (%data-vector queue) (wrap-index queue index)) value)
      (error 'invalid-queue-index-error :queue queue :index index)))

(declaim (inline peek))
(declaim (ftype (function (queue) (values data boolean &optional)) peek))
(defun peek (queue)
  "Return the first item in QUEUE and T as multiple values if QUEUE is
not empty, NIL and NIL otherwise."
  (declare #.*optimize-qualities*)
  (if (empty-p queue)
      (values nil nil)
      (values (svref (%data-vector queue) (%head queue)) t)))

(declaim (ftype (function (queue data-vector) data-vector) refill-queue-contents))
(defun refill-queue-contents (queue new-data-vector)
  "Copy the contents QUEUE that are potentially wrapped into a contiguous
vector."
  (declare #.*optimize-qualities*)
  (let* ((head (%head queue))
         (size (%size queue))
         (first-part-length (min size (- (capacity queue) head))))
    (replace new-data-vector
             (%data-vector queue)
             :start2 head
             :end2 (+ head first-part-length))
    (replace new-data-vector
             (%data-vector queue)
             :start1 first-part-length
             :end2 (- size first-part-length)))
  new-data-vector)

(declaim (ftype (function (queue) (values)) trim))
(defun trim (queue)
  "Reduce the QUEUE capacity to its current size, with a minimum capacity
of 1."
  (declare #.*optimize-qualities*)
  (unless (or (empty-p queue) (= (capacity queue) (%size queue)))
    (let ((new-data-vector (make-array (%size queue) :element-type 'data)))
      (if (zerop (%head queue))
          (replace new-data-vector (%data-vector queue))
          (refill-queue-contents queue new-data-vector))
      (setf (%data-vector queue) new-data-vector
            (%head queue) 0
            (%tail queue) 0)))
  (values))

(declaim (ftype (function (queue)) extend))
(defun extend (queue)
  "Grow the data vector of QUEUE to make room for more items. QUEUE is
assumed to be full."
  (declare #.*optimize-qualities*)
  (let ((old-data-vector (%data-vector queue))
        (head (%head queue)))
    (let* ((old-length (length old-data-vector))
           (new-length (* old-length (%extension-factor queue))))
      (when (>= new-length array-dimension-limit)
        (error "Reached ARRAY-DIMENSION-LIMIT ~d while resizing vector: ~
                new length is ~d."
               array-dimension-limit new-length))
      (let ((new-data-vector (make-array new-length :element-type 'data)))
        (if (zerop head)
            (replace new-data-vector old-data-vector)
            (refill-queue-contents queue new-data-vector))
        (setf (%data-vector queue) new-data-vector
              (%head queue) 0
              (%tail queue) old-length)))))

(defmacro do-queue ((item queue &optional result) &body body)
  "Like DOLIST but for queues."
  (a:with-gensyms (i)
    (a:once-only (queue)
      `(dotimes (,i (%size ,queue) ,result)
         (let ((,item (qref ,queue ,i)))
           ,@body)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; Enqueueing.

(declaim (ftype (function (queue data) (values)) enqueue))
(defun enqueue (queue item)
  "Add ITEM at the end of QUEUE."
  (declare #.*optimize-qualities*)
  (cond ((empty-p queue)
         (setf (%head queue) 0
               (%tail queue) 0))
        ((= (capacity queue) (%size queue))
         (unless (%extendable-p queue)
           (error 'queue-size-limit-reached :queue queue :item item))
         (extend queue)))
  (setf (svref (%data-vector queue) (%tail queue)) item
        (%tail queue) (next-index queue (%tail queue)))
  (incf (%size queue))
  (values))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; Dequeueing.

(declaim (ftype (function (queue) (values data boolean &optional)) dequeue))
(defun dequeue (queue)
  "Remove the first item in QUEUE and return it. The second return value
is T if an item was found or NIL if QUEUE was empty."
  (declare #.*optimize-qualities*)
  (if (empty-p queue)
      (values nil nil)
      (values
       (prog1 (shiftf (svref (%data-vector queue) (%head queue)) nil)
         (decf (%size queue))
         (if (empty-p queue)
             (setf (%head queue) -1
                   (%tail queue) -1)
             (setf (%head queue) (next-index queue (%head queue)))))
       t)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; Conditions.

(defun report-invalid-queue-index-error (condition stream)
  (let ((queue (invalid-queue-index-error-queue condition))
        (index (invalid-queue-index-error-index condition)))
    (if (integerp index)
        (format stream "Invalid index ~s for ~s, ~
                        should be a non-negative integer below ~d."
                index queue (%size queue))
        (format stream "~s is not of type INTEGER." index))))

(define-condition invalid-queue-index-error (error)
  ((queue :initarg :queue :reader invalid-queue-index-error-queue)
   (index :initarg :index :reader invalid-queue-index-error-index))
  (:default-initargs
   :queue (a:required-argument :queue)
   :index (a:required-argument :index))
  (:report report-invalid-queue-index-error))

(defun report-queue-size-limit-reached (condition stream)
  (let ((queue (queue-size-limit-reached-queue condition))
        (item (queue-size-limit-reached-item condition)))
    (format stream "Size limit (~d) reached for non-extendable ~
                    queue ~s, item ~s cannot be enqueued."
            (capacity queue) queue item)))

(define-condition queue-size-limit-reached (error)
  ((queue :initarg :queue :reader queue-size-limit-reached-queue)
   (item :initarg :item :reader queue-size-limit-reached-item))
  (:default-initargs
   :queue (a:required-argument :queue)
   :item (a:required-argument :item))
  (:report report-queue-size-limit-reached))
