(in-package :lisp-chat/server)

(defun build-push-payload (from content channel)
  "Build a JSON payload string for Web Push notifications, truncating long content."
  (let* ((max-body 300)
         (readable (format-push-body content))
         (truncated (if (> (length readable) max-body)
                        (concatenate 'string (subseq readable 0 (- max-body 3)) "...")
                        readable))
         (is-dm (and (stringp channel) (startswith (string-downcase channel) "dm:")))
         (channel-name (string-left-trim "#" (or channel "general")))
         (url (if is-dm
                  (format nil "/?dm=~a" (quri:url-encode from))
                  (format nil "/?~a" (quri:url-encode channel-name))))
         (title (if is-dm
                    (format nil "DM — @~a" from)
                    (format nil "~a — @~a" channel from)))
         (ht (make-hash-table :test 'equal)))
    (setf (gethash "title" ht) title
          (gethash "body" ht) truncated
          (gethash "channel" ht) channel
          (gethash "from" ht) from
          (gethash "url" ht) url)
    (with-output-to-string (s)
      (yason:encode ht s))))

(defparameter *push-worker-count* 4
  "Number of dedicated worker threads for sending Web Push notifications.")

(defparameter *push-queue-max-size* 256
  "Maximum number of pending Web Push jobs queued before dropping new jobs.")

(defparameter *push-ttl-seconds* 86400
  "Default Web Push TTL (24 hours) so push services retain messages for offline devices.")

(defparameter *push-urgency* "high"
  "Default Web Push Urgency header for mentions and replies.")

(defparameter *push-max-retries* 3
  "Maximum number of retry attempts for transient Web Push delivery failures.")

(defparameter *push-retry-base-delay-seconds* 2
  "Base delay in seconds for exponential backoff (base * 2^attempt).")

(defparameter *push-retry-max-delay-seconds* 60
  "Maximum backoff delay in seconds between Web Push retry attempts.")

(defstruct push-job
  session-id
  sub-json
  payload
  vapid-public-key
  vapid-private-key
  vapid-subject
  (attempt 0 :type integer))

(defvar *push-queue-head* nil)
(defvar *push-queue-tail* nil)
(defvar *push-queue-size* 0)
(defvar *push-queue-lock* (bt:make-lock "push-queue-lock"))
(defvar *push-queue-semaphore* (bt:make-semaphore :name "push-queue-semaphore"))
(defvar *push-workers* nil)
(defvar *push-workers-lock* (bt:make-lock "push-workers-lock"))
(defvar *push-workers-running* nil)

(defvar *push-retry-queue* nil
  "Sorted list of (ready-internal-time . push-job) awaiting backoff retry.")
(defvar *push-retry-lock* (bt:make-lock "push-retry-lock"))
(defvar *push-retry-cv* (bt:make-condition-variable :name "push-retry-cv"))
(defvar *push-retry-thread* nil)

(defun extract-retry-after-seconds (err)
  "Extract numeric Retry-After seconds from a dexador HTTP error, or NIL."
  (when (typep err 'dex:http-request-failed)
    (handler-case
        (let* ((headers (dex:response-headers err))
               (raw (when (hash-table-p headers)
                      (or (gethash "retry-after" headers)
                          (gethash "Retry-After" headers)))))
          (when (stringp raw)
            (let ((secs (parse-integer (string-trim '(#\Space #\Tab) raw) :junk-allowed t)))
              (when (and secs (plusp secs))
                secs))))
      (error () nil))))

(defun compute-push-retry-delay (attempt &optional retry-after)
  "Compute exponential backoff delay in seconds for ATTEMPT, honoring optional RETRY-AFTER."
  (let ((computed (or retry-after
                      (* *push-retry-base-delay-seconds* (expt 2 attempt)))))
    (min *push-retry-max-delay-seconds* (max 0 computed))))

(defun schedule-push-retry (job delay-seconds)
  "Schedule JOB for re-enqueue after DELAY-SECONDS on the dedicated retry scheduler."
  (let ((ready-at (+ (get-internal-real-time)
                     (round (* delay-seconds internal-time-units-per-second))))
        (scheduled nil))
    (bt:with-lock-held (*push-retry-lock*)
      (when (< (length *push-retry-queue*) *push-queue-max-size*)
        (incf (push-job-attempt job))
        (setf *push-retry-queue*
              (merge 'list
                     *push-retry-queue*
                     (list (cons ready-at job))
                     #'<
                     :key #'car))
        (setf scheduled t)
        (bt:condition-notify *push-retry-cv*)))
    scheduled))

(defun push-retry-scheduler-loop ()
  "Single scheduler thread that waits for backoff timers and re-enqueues due PUSH-JOBs."
  (loop
    (let ((due-jobs nil))
      (bt:with-lock-held (*push-retry-lock*)
        (loop
          (unless *push-workers-running*
            (return-from push-retry-scheduler-loop))
          (if (null *push-retry-queue*)
              (bt:condition-wait *push-retry-cv* *push-retry-lock*)
              (let ((now (get-internal-real-time))
                    (next-ready (caar *push-retry-queue*)))
                (if (<= next-ready now)
                    (progn
                      (loop while (and *push-retry-queue*
                                       (<= (caar *push-retry-queue*) now))
                            do (push (cdr (pop *push-retry-queue*)) due-jobs))
                      (return))
                    (let ((wait-secs (/ (- next-ready now)
                                        (float internal-time-units-per-second))))
                      (bt:condition-wait *push-retry-cv* *push-retry-lock*
                                         :timeout (max 0.01 wait-secs))))))))
      (dolist (job (nreverse due-jobs))
        (when *push-workers-running*
          (enqueue-push-job job))))))

(defun handle-transient-push-error (job err)
  "Retry JOB with exponential backoff if attempts remain; otherwise log final failure."
  (let ((attempt (push-job-attempt job)))
    (if (< attempt *push-max-retries*)
        (let* ((retry-after (extract-retry-after-seconds err))
               (delay (compute-push-retry-delay attempt retry-after)))
          (debug-format t "[warn] push failed for session ~a (attempt ~a/~a), retrying in ~as: ~a~%"
                        (push-job-session-id job)
                        (1+ attempt)
                        (1+ *push-max-retries*)
                        delay
                        err)
          (schedule-push-retry job delay))
        (debug-format t "[warn] push permanently failed for session ~a after ~a attempts: ~a~%"
                      (push-job-session-id job)
                      (1+ attempt)
                      err))))

(defun deliver-push-job (job)
  "Send a single PUSH-JOB via Web Push, cleaning up invalid subscriptions (400/401/403/404/410)
   and retrying transient failures (429/5xx/network) with exponential backoff."
  (handler-case
      (cl-web-push:send-push-notification
       (push-job-sub-json job)
       (push-job-payload job)
       (push-job-vapid-public-key job)
       (push-job-vapid-private-key job)
       (push-job-vapid-subject job)
       :ttl *push-ttl-seconds*
       :urgency *push-urgency*)
    (dex:http-request-gone (e)
      (debug-format t "[warn] push 410 Gone for session ~a, removing subscription: ~a~%"
                    (push-job-session-id job) e)
      (unsubscribe-push-session (push-job-session-id job) (push-job-sub-json job)))
    (dex:http-request-not-found (e)
      (debug-format t "[warn] push 404 Not Found for session ~a, removing subscription: ~a~%"
                    (push-job-session-id job) e)
      (unsubscribe-push-session (push-job-session-id job) (push-job-sub-json job)))
    (dex:http-request-bad-request (e)
      (debug-format t "[warn] push 400 Bad Request for session ~a, removing subscription: ~a~%"
                    (push-job-session-id job) e)
      (unsubscribe-push-session (push-job-session-id job) (push-job-sub-json job)))
    (dex:http-request-unauthorized (e)
      (debug-format t "[warn] push 401 Unauthorized for session ~a, removing subscription: ~a~%"
                    (push-job-session-id job) e)
      (unsubscribe-push-session (push-job-session-id job) (push-job-sub-json job)))
    (dex:http-request-forbidden (e)
      (debug-format t "[warn] push 403 Forbidden for session ~a, removing subscription: ~a~%"
                    (push-job-session-id job) e)
      (unsubscribe-push-session (push-job-session-id job) (push-job-sub-json job)))
    (error (e)
      (handle-transient-push-error job e))))

(defun dequeue-push-job ()
  "Pop the oldest PUSH-JOB from the FIFO queue, or NIL if empty."
  (bt:with-lock-held (*push-queue-lock*)
    (when *push-queue-head*
      (let ((job (car *push-queue-head*)))
        (setf *push-queue-head* (cdr *push-queue-head*))
        (unless *push-queue-head*
          (setf *push-queue-tail* nil))
        (decf *push-queue-size*)
        job))))

(defun push-worker-loop ()
  "Worker thread loop that consumes and delivers queued Web Push jobs."
  (loop
    (bt:wait-on-semaphore *push-queue-semaphore*)
    (let ((job (dequeue-push-job)))
      (cond
        ((null job)
         (unless *push-workers-running*
           (return)))
        (t
         (handler-case
             (deliver-push-job job)
           (error (e)
             (debug-format t "[warn] push worker error: ~a~%" e))))))))

(defun start-push-workers (&optional (count *push-worker-count*))
  "Start up to COUNT push notification worker threads and retry scheduler (idempotent)."
  (bt:with-lock-held (*push-workers-lock*)
    (setf *push-workers-running* t)
    (setf *push-workers* (remove-if-not #'bt:thread-alive-p *push-workers*))
    (loop for idx from (length *push-workers*) below count
          do (push (bt:make-thread #'push-worker-loop
                                   :name (format nil "Push worker ~a" (1+ idx)))
                   *push-workers*))
    (unless (and *push-retry-thread* (bt:thread-alive-p *push-retry-thread*))
      (setf *push-retry-thread*
            (bt:make-thread #'push-retry-scheduler-loop
                            :name "Push retry scheduler")))
    (length *push-workers*)))

(defun stop-push-workers ()
  "Gracefully stop all push notification worker threads and retry scheduler."
  (let ((workers nil)
        (retry-thread nil))
    (bt:with-lock-held (*push-workers-lock*)
      (setf *push-workers-running* nil)
      (setf workers *push-workers*)
      (setf *push-workers* nil)
      (setf retry-thread *push-retry-thread*)
      (setf *push-retry-thread* nil))
    (bt:with-lock-held (*push-retry-lock*)
      (setf *push-retry-queue* nil)
      (bt:condition-notify *push-retry-cv*))
    (when (and retry-thread (bt:thread-alive-p retry-thread))
      (handler-case
          (bt:join-thread retry-thread)
        (error () nil)))
    (let ((alive (remove-if-not #'bt:thread-alive-p workers)))
      (dotimes (i (length alive))
        (declare (ignore i))
        (bt:signal-semaphore *push-queue-semaphore*))
      (dolist (w alive)
        (handler-case
            (bt:join-thread w)
          (error () nil))))))

(defun enqueue-push-job (job)
  "Enqueue JOB into the bounded push worker queue. Returns T if queued, NIL if dropped."
  (unless *push-workers-running*
    (start-push-workers))
  (let ((enqueued nil))
    (bt:with-lock-held (*push-queue-lock*)
      (if (< *push-queue-size* *push-queue-max-size*)
          (let ((cell (list job)))
            (if *push-queue-tail*
                (setf (cdr *push-queue-tail*) cell
                      *push-queue-tail* cell)
                (setf *push-queue-head* cell
                      *push-queue-tail* cell))
            (incf *push-queue-size*)
            (setf enqueued t))
          (debug-format t "[warn] push queue full (~a), dropping notification for session ~a~%"
                        *push-queue-max-size* (push-job-session-id job))))
    (when enqueued
      (bt:signal-semaphore *push-queue-semaphore*))
    enqueued))

(defun push-notification (session-id from content &key (channel "#general"))
  "Enqueue Web Push notifications for SESSION-ID from FROM as CONTENT."
  (let ((subs (bt:with-lock-held (*push-subscriptions-lock*)
                (loop for s in (gethash session-id *push-subscriptions*)
                      when (stringp s) collect s))))
    (when (and subs *vapid-public-key* *vapid-private-key*)
      (let ((payload (build-push-payload from content channel))
            (pub *vapid-public-key*)
            (priv *vapid-private-key*)
            (subj *vapid-subject*))
        (dolist (sub-json subs)
          (enqueue-push-job
           (make-push-job :session-id session-id
                          :sub-json sub-json
                          :payload payload
                          :vapid-public-key pub
                          :vapid-private-key priv
                          :vapid-subject subj)))))))

(defun notify-message-targets (message-raw)
  "Dispatch Web Push notifications for all mentioned or replied-to users in MESSAGE-RAW."
  (unless (member (message-from message-raw) '("@server" "@command") :test #'equal)
    (let ((targets (extract-notification-targets (message-content message-raw))))
      (dolist (user targets)
        (unless (string-equal user (message-from message-raw))
          (let ((sessions nil))
            (bt:with-lock-held (*username-to-sessions-lock*)
              (maphash (lambda (k v)
                         (when (string-equal k user)
                           (setf sessions (append sessions v))))
                       *username-to-sessions*))
            (dolist (sid (remove-duplicates sessions :test #'string-equal))
              (push-notification sid
                                 (message-from message-raw)
                                 (message-content message-raw)
                                 :channel (message-channel message-raw)))))))))
