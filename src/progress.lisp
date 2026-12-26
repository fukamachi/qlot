(defpackage #:qlot/progress
  (:use #:cl)
  (:import-from #:qlot/logger
                #:*terminal*
                #:*debug*
                #:warn-masked
                #:print-condition-backtrace)
  (:import-from #:qlot/credentials
                #:mask-credentials)
  (:import-from #:qlot/color
                #:color-text)
  (:import-from #:qlot/utils/cli
                #:*install-workers-alive-predicate*)
  (:import-from #:bordeaux-threads)
  (:import-from #:lparallel
                #:pmapc
                #:task-handler-bind
                #:*kernel*
                #:make-kernel)
  (:import-from #:lparallel.queue
                #:make-queue
                #:push-queue
                #:pop-queue)
  (:export #:make-progress
           #:make-line
           #:print-progress
           #:refresh-progress-line
           #:add-line
           #:progress
           #:run-in-parallel
           #:*install-workers-alive-predicate*))
(in-package #:qlot/progress)

(defgeneric print-progress (object body stream))

(defstruct (progress-line
             (:constructor %make-line (header)))
  (type :in-progress :type (or null (member :in-progress :done :aborted)))
  (header "" :type string)
  (body "" :type string)
  (masked-body "" :type string))

(defun make-line (header)
  (%make-line (mask-credentials header)))

(defun mask-body (line body)
  "Return BODY without the credentials in it. A redraw with the same body doesn't mask it again."
  (unless (string= body (progress-line-body line))
    (setf (progress-line-masked-body line) (mask-credentials body)
          (progress-line-body line) body))
  (progress-line-masked-body line))

(defun progress-symbol (type)
  (ecase type
    (:in-progress
     (color-text :yellow
                 (string (code-char 9679))))
    (:done
     (color-text :green
                 (string (code-char 10003))))
    (:aborted
     (color-text :red
                 (string (code-char 10799))))
    ('nil nil)))

(defmethod print-progress ((object progress-line) body stream)
  (format stream "~@[~A ~]~A  ~A~%"
          (progress-symbol (progress-line-type object))
          (progress-line-header object)
          (color-text :gray (mask-body object body))))

(defstruct (progress-manager (:constructor %make-progress-manager))
  (lines nil :type list)
  (stream nil :type (or stream null))
  (lock (bt2:make-lock :name "progress-manager-lock")
        :type bt2:lock))

(defun make-progress (line-or-lines &key (stream *standard-output*))
  (let ((lines (if (listp line-or-lines)
                   line-or-lines
                   (list line-or-lines))))
    (assert (every (lambda (line) (typep line 'progress-line)) lines))
    (%make-progress-manager :lines lines
                            :stream stream)))

(defmacro with-manager-lock ((manager) &body body)
  `(bt2:with-lock-held ((progress-manager-lock ,manager))
     ,@body))

(defmethod print-progress ((manager progress-manager) body stream)
  (with-manager-lock (manager)
    (loop for line in (progress-manager-lines manager)
          do (print-progress line body stream)))
  (values))

(defvar *progress-output* nil)

(defun move-up (n)
  (when *terminal*
    (format *progress-output* "~C[~DA" #\Esc n)))

(defun clear-line ()
  (if *terminal*
      (format *progress-output* "~C[2K" #\Esc)
      (fresh-line *progress-output*)))

(defmacro with-excursion ((stream) &body body)
  `(let ((*progress-output* ,stream))
     (when *terminal*
       (format *progress-output* "~C[s" #\Esc))
     (prog1 (progn ,@body)
       (when *terminal*
         (format *progress-output* "~C[u" #\Esc))
       (force-output *progress-output*))))

(defun refresh-progress-line (manager line body)
  (check-type manager progress-manager)
  (check-type line progress-line)
  (check-type body string)
  (assert (find line (progress-manager-lines manager) :test 'eq))
  (with-manager-lock (manager)
    (let* ((lines (progress-manager-lines manager))
           (pos (position line lines :test 'eq))
           (len (length lines)))
      (with-excursion ((progress-manager-stream manager))
        (when pos
          (move-up (- len pos))
          (clear-line))
        (print-progress line body (progress-manager-stream manager)))))
  (values))

(defun add-line (manager header &key (initial-body ""))
  (check-type manager progress-manager)
  (let ((new-line (make-line header)))
    (with-manager-lock (manager)
      (print-progress new-line initial-body (progress-manager-stream manager))
      (if (progress-manager-lines manager)
          (setf (cdr (last (progress-manager-lines manager)))
                (list new-line))
          (setf (progress-manager-lines manager)
                (list new-line))))
    new-line))

(defvar *mailbox*)
(defvar *progress-line*)

#+(and sbcl (not win32))
(defun shutdown-thread-alive-p (thread)
  (etypecase thread
    (sb-thread:thread (sb-thread:thread-alive-p thread))
    (bt2:thread (bt2:thread-alive-p thread))))

#+(and sbcl (not win32))
(defun await-install-shutdown (threads)
  (let ((workers (rest threads)))
    (setf *install-workers-alive-predicate*
          (lambda () (some #'shutdown-thread-alive-p workers))))
  (let ((deadline (+ (get-internal-real-time) internal-time-units-per-second)))
    (loop while (and (some #'shutdown-thread-alive-p threads)
                     (< (get-internal-real-time) deadline))
          do (sleep 0.05d0))))

(defun progress (type &optional control &rest args)
  (when (boundp '*progress-line*)
    (unless (keywordp type)
      (push control args)
      (psetf control type
             type nil))
    (when type
      (setf (progress-line-type *progress-line*) type))
    (let ((text (apply #'format nil control args)))
      (push-queue (cons *progress-line* text) *mailbox*)
      text)))

(defun run-in-parallel (worker-fn jobs &key (concurrency 1) job-header-fn failed-fn)
  (declare (ignorable concurrency))
  (let* ((manager (make-progress nil))
         (*mailbox* (make-queue))
         (bt2:*default-special-bindings* (cons `(*mailbox* . ,*mailbox*)
                                               bt2:*default-special-bindings*))
         (progress-thread
           (bt2:make-thread
            (lambda ()
              (handler-case
                  (loop for update = (pop-queue *mailbox*)
                        until (eq update :stop)
                        do (refresh-progress-line manager (car update) (cdr update)))
                (error (condition) condition)))
            :name "qlot progress manager")))
    (unwind-protect
         #+(or ecl clasp win32)
         (dolist (job jobs)
           (let ((*progress-line*
                   (add-line manager
                             (funcall (or job-header-fn #'princ-to-string) job))))
             (funcall worker-fn job)))
         #-(or ecl clasp win32)
         (let ((*kernel* (make-kernel concurrency
                                      :bindings bt2:*default-special-bindings*))
               (cancelled nil))
           (unwind-protect
                (multiple-value-prog1
                    (task-handler-bind ((error #'lparallel:invoke-transfer-error))
                      (pmapc
                       (lambda (job)
                         (unless cancelled
                           (let ((*progress-line*
                                   (add-line manager
                                             (funcall (or job-header-fn #'princ-to-string) job))))
                             (handler-bind ((error
                                              (lambda (e)
                                                (when *debug*
                                                  (print-condition-backtrace e))
                                                (when failed-fn
                                                  (funcall failed-fn)))))
                               (funcall worker-fn job)))))
                       jobs))
                  (lparallel:end-kernel :wait t))
             (setf cancelled t)
             (let ((threads (lparallel:end-kernel :wait nil)))
               #+(and sbcl (not win32))
               (when (and threads (boundp '*install-workers-alive-predicate*))
                 (await-install-shutdown threads))
               #-(and sbcl (not win32))
               (declare (ignore threads)))))
      (push-queue :stop *mailbox*)
      (let ((failure (bt2:join-thread progress-thread)))
        (when failure
          (warn-masked "Progress drawing failed: ~A" failure))))))
