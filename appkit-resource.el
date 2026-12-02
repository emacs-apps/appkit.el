;;; appkit-resource.el --- Managed presentation resource companion  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 0WD0

;;; Commentary:

;; App-scoped logical presentation resources over a bounded process-wide
;; acquisition broker.  Renderer demands are committed only after successful
;; buffer presentation.  Completion uses internal control envelopes and never
;; invokes client update or advances the domain revision.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'appkit-cleanup)
(require 'appkit-effect)
(require 'appkit-loop)

(declare-function appkit-app-identity "appkit-app")
(declare-function appkit-app-live-p "appkit-app")
(declare-function appkit-app-loop "appkit-app")
(declare-function appkit-app-resource-coordinator "appkit-app")
(declare-function appkit-surface-app "appkit-surface")
(declare-function appkit-surface-buffer "appkit-surface")
(declare-function appkit-surface-live-p "appkit-surface")
(declare-function appkit-surface--owns-host-p "appkit-surface")
(declare-function appkit-surface-loop "appkit-surface")
(declare-function appkit-surface-renderer "appkit-surface")
(declare-function appkit-generated-renderer-resource-request "appkit-surface")

(cl-defstruct (appkit-resource-value
               (:constructor appkit-resource-value-create)
               (:copier nil))
  "A presentation VALUE with RELEASE owned by its last broker interest.
A loader may pass this wrapper to its success callback.  RELEASE is called
once after all interests detach, including for a stale or late completion."
  value
  release
  claimed-p)

(cl-defstruct (appkit-resource-demand
               (:constructor appkit-resource-demand-create)
               (:copier nil))
  "One owned presentation-resource acquisition demand.
With cache-policy `while-interested', the last observer releases the value
or cancels pending work.  The default policy, `retain', keeps the entry in
the App until replacement or shutdown."
  key
  input
  loader
  acquisition-identity
  sharing-policy
  cache-policy)

(cl-defstruct (appkit-resource-interest
               (:constructor appkit-resource-interest-create)
               (:copier nil))
  "One resource KEY retained by projected ROW-KEYS."
  key
  row-keys)

(cl-defstruct (appkit-resource--projected-interest
               (:include appkit-resource-interest)
               (:copier nil))
  "A ready value retained for previously visible rows in this projection."
  last-visible demand)

(cl-defstruct (appkit-resource-interest-update
               (:constructor appkit-resource-interest-update-create)
               (:copier nil))
  "A Renderer interest update whose MODE is `unchanged' or `replace'."
  mode
  entries)

(cl-defstruct (appkit-render-result
               (:constructor appkit-render-result-create)
               (:copier nil))
  "Closed companion result returned by a successful Renderer phase."
  resource-demands
  resource-interest-update)

(cl-defstruct (appkit-resource-state
               (:constructor appkit-resource--state-create)
               (:copier nil))
  "Stable presentation state for one logical resource."
  status
  value
  reason)

(cl-defstruct (appkit-resource--entry
               (:constructor appkit-resource--entry-create)
               (:copier nil))
  coordinator
  key
  input
  demand
  state
  acquisition
  token)

(cl-defstruct (appkit-resource--coordinator
               (:constructor appkit-resource--coordinator-create-internal)
               (:copier nil))
  app
  entries
  interests
  max-entries
  max-interests
  alive-p)

(cl-defstruct (appkit-resource--acquisition
               (:constructor appkit-resource--acquisition-create)
               (:copier nil))
  broker
  identity
  input
  loader
  token
  state
  leases
  cancellation
  queued-p
  value
  release
  reason)

(cl-defstruct (appkit-resource--broker
               (:constructor appkit-resource--broker-create)
               (:copier nil))
  acquisitions
  active-count
  max-active
  queue-head
  queue-tail
  queue-count
  max-queued)

(cl-defstruct (appkit-resource--coordinator-delivery
               (:constructor appkit-resource--coordinator-delivery-create)
               (:copier nil))
  coordinator
  entry
  token
  status
  payload)

(cl-defstruct (appkit-resource--surface-delivery
               (:constructor appkit-resource--surface-delivery-create)
               (:copier nil))
  coordinator
  surface
  incarnation
  keys)

(defconst appkit-resource-default-entry-limit 256)
(defconst appkit-resource-default-interest-limit 512)
(defconst appkit-resource-default-broker-active-limit 32)
(defconst appkit-resource-default-broker-queue-limit 128)

(defvar appkit-resource--broker
  (appkit-resource--broker-create
   :acquisitions (make-hash-table :test #'equal)
   :active-count 0
   :max-active appkit-resource-default-broker-active-limit
   :queue-count 0
   :max-queued appkit-resource-default-broker-queue-limit)
  "Process-wide bounded physical acquisition broker.")

(defun appkit-resource--proper-bounded-list-p (value limit)
  "Return non-nil when VALUE is a proper list no longer than LIMIT."
  (let ((remaining value) (count 0))
    (while (and (consp remaining) (<= count limit))
      (setq remaining (cdr remaining)
            count (1+ count)))
    (and (null remaining) (<= count limit))))

(defun appkit-resource--validate-demand (demand)
  "Return validated resource DEMAND."
  (unless (appkit-resource-demand-p demand)
    (signal 'wrong-type-argument (list 'appkit-resource-demand-p demand)))
  (unless (appkit-resource-demand-key demand)
    (error "Resource demand key must be non-nil"))
  (unless (functionp (appkit-resource-demand-loader demand))
    (error "Resource demand loader is not callable"))
  (unless (appkit-resource-demand-acquisition-identity demand)
    (error "Resource acquisition identity must be non-nil"))
  (unless (memq (or (appkit-resource-demand-sharing-policy demand)
                    'app-private)
                '(app-private shared))
    (error "Unsupported resource sharing policy: %S"
           (appkit-resource-demand-sharing-policy demand)))
  (unless (memq (or (appkit-resource-demand-cache-policy demand) 'retain)
                '(retain while-interested))
    (error "Unsupported resource cache policy: %S"
           (appkit-resource-demand-cache-policy demand)))
  demand)

(cl-defstruct (appkit-resource--pending
               (:constructor appkit-resource--pending-create)
               (:copier nil))
  completions
  coordinator-wake-p
  surfaces)

(defvar appkit-resource--pending-by-coordinator
  (make-hash-table :test #'eq :weakness 'key)
  "Transient notification queues keyed by their exact owning coordinator.
Keeping delivery bookkeeping separate also leaves live coordinator records
valid across source reloads.")

(defun appkit-resource--pending-state (coordinator &optional create)
  "Return COORDINATOR's notification queues, creating them when CREATE."
  (or (gethash coordinator appkit-resource--pending-by-coordinator)
      (when create
        (puthash coordinator
                 (appkit-resource--pending-create
                  :completions (make-hash-table :test #'equal)
                  :surfaces (make-hash-table :test #'eq))
                 appkit-resource--pending-by-coordinator))))

(defun appkit-resource-coordinator-create (app &optional entry-limit interest-limit)
  "Create APP's logical resource coordinator."
  (appkit-resource--coordinator-create-internal
   :app app
   :entries (make-hash-table :test #'equal)
   :interests (make-hash-table :test #'eq)
   :max-entries (or entry-limit appkit-resource-default-entry-limit)
   :max-interests (or interest-limit appkit-resource-default-interest-limit)
   :alive-p t))

(defun appkit-resource--broker-key (coordinator demand)
  "Return physical broker identity for COORDINATOR and DEMAND."
  (pcase (or (appkit-resource-demand-sharing-policy demand) 'app-private)
    ('shared (list 'shared
                   (appkit-resource-demand-acquisition-identity demand)))
    ('app-private
     (list 'app-private
           (appkit-app-identity
            (appkit-resource--coordinator-app coordinator))
           (appkit-resource-demand-acquisition-identity demand)))))

(defun appkit-resource--entry-current-p (entry)
  "Return non-nil when ENTRY still owns its coordinator key and token."
  (let ((coordinator (appkit-resource--entry-coordinator entry)))
    (and (appkit-resource--coordinator-alive-p coordinator)
         (eq entry
             (gethash (appkit-resource--entry-key entry)
                      (appkit-resource--coordinator-entries coordinator))))))

(defun appkit-resource--post-coordinator (entry status payload)
  "Post ENTRY completion STATUS and PAYLOAD to its App coordinator.
The first completion wakes the App; later completions share that wake."
  (when (appkit-resource--entry-current-p entry)
    (let* ((coordinator (appkit-resource--entry-coordinator entry))
           (pending (appkit-resource--pending-state coordinator t))
           (delivery (appkit-resource--coordinator-delivery-create
                      :coordinator coordinator
                      :entry entry
                      :token (appkit-resource--entry-token entry)
                      :status status
                      :payload payload)))
      (if (appkit-resource--pending-coordinator-wake-p pending)
          (puthash (appkit-resource--entry-key entry) delivery
                   (appkit-resource--pending-completions pending))
        (setf (appkit-resource--pending-coordinator-wake-p pending) t)
        (let* ((loop (appkit-app-loop
                      (appkit-resource--coordinator-app coordinator)))
               (outcome (appkit-loop--post-control-addressed
                         loop delivery (appkit-loop-incarnation loop))))
          (when (eq outcome 'full)
            (appkit-loop--enter-fault
             loop '(error "Resource coordinator completion lane is full") nil)))))))

(defun appkit-resource--broker-remove-queued (acquisition)
  "Remove queued ACQUISITION from its broker."
  (when (appkit-resource--acquisition-queued-p acquisition)
    (let* ((broker (appkit-resource--acquisition-broker acquisition))
           (queue (appkit-resource--broker-queue-head broker)))
      (setq queue (delq acquisition queue))
      (setf (appkit-resource--broker-queue-head broker) queue
            (appkit-resource--broker-queue-tail broker) (last queue)
            (appkit-resource--broker-queue-count broker) (length queue)
            (appkit-resource--acquisition-queued-p acquisition) nil))))

(defun appkit-resource--broker-retire (acquisition cancel-p)
  "Retire ACQUISITION, release its slot and value, and continue queued work."
  (let ((broker (appkit-resource--acquisition-broker acquisition))
        (release (appkit-resource--acquisition-release acquisition)))
    (appkit-resource--broker-remove-queued acquisition)
    (when (eq (appkit-resource--acquisition-state acquisition) 'active)
      (setf (appkit-resource--broker-active-count broker)
            (1- (appkit-resource--broker-active-count broker))))
    (setf (appkit-resource--acquisition-state acquisition) 'retired
          (appkit-resource--acquisition-release acquisition) nil)
    ;; A cleanup callback may request this identity again.
    (let ((key (appkit-resource--acquisition-identity acquisition))
          (acquisitions (appkit-resource--broker-acquisitions broker)))
      (when (eq acquisition (gethash key acquisitions))
        (remhash key acquisitions)))
    (unwind-protect
        (unwind-protect
            (when (and cancel-p
                       (appkit-resource--acquisition-cancellation acquisition))
              (let ((capability
                     (appkit-resource--acquisition-cancellation acquisition)))
                (setf (appkit-resource--acquisition-cancellation acquisition) nil)
                (when-let* ((cancel (appkit-cancellation-cancel capability)))
                  (funcall cancel))))
          (when release (funcall release)))
      (appkit-resource--broker-start-next broker))))

(defun appkit-resource--broker-start-next (broker)
  "Start queued broker work while BROKER has capacity."
  (while (and (< (appkit-resource--broker-active-count broker)
                 (appkit-resource--broker-max-active broker))
              (appkit-resource--broker-queue-head broker))
    (let* ((acquisition (car (appkit-resource--broker-queue-head broker)))
           (rest (cdr (appkit-resource--broker-queue-head broker))))
      (setf (appkit-resource--broker-queue-head broker) rest
            (appkit-resource--broker-queue-tail broker) (last rest)
            (appkit-resource--broker-queue-count broker)
            (1- (appkit-resource--broker-queue-count broker))
            (appkit-resource--acquisition-queued-p acquisition) nil)
      (appkit-resource--broker-start acquisition))))

(defun appkit-resource--broker-settle (acquisition token status payload)
  "Settle ACQUISITION identified by TOKEN with STATUS and PAYLOAD."
  (when (and (appkit-resource-value-p payload)
             (appkit-resource-value-claimed-p payload))
    (setq payload nil status 'ignored))
  (let* ((retained (and (eq status 'ready) (appkit-resource-value-p payload)))
         (release (and retained (appkit-resource-value-release payload))))
    (when (and retained (not (functionp release)))
      (error "Resource value release is not callable"))
    (when retained
      (setf (appkit-resource-value-claimed-p payload) t))
    (if (not (and (not (eq status 'ignored)) (eq token (appkit-resource--acquisition-token acquisition))
                  (eq (appkit-resource--acquisition-state acquisition) 'active)))
        (when release (funcall release))
      (let ((broker (appkit-resource--acquisition-broker acquisition)))
        (setf (appkit-resource--acquisition-state acquisition) status
              (appkit-resource--acquisition-value acquisition)
              (and (eq status 'ready)
                   (if retained (appkit-resource-value-value payload) payload))
              (appkit-resource--acquisition-release acquisition) release
              (appkit-resource--acquisition-reason acquisition)
              (and (eq status 'failed) payload)
              (appkit-resource--acquisition-cancellation acquisition) nil
              (appkit-resource--broker-active-count broker)
              (1- (appkit-resource--broker-active-count broker)))
        (dolist (entry (copy-sequence
                        (appkit-resource--acquisition-leases acquisition)))
          (appkit-resource--post-coordinator
           entry status (if retained (appkit-resource-value-value payload) payload)))
        (appkit-resource--broker-start-next broker)
        t))))

(defun appkit-resource--broker-fault (acquisition condition)
  "Retire ACQUISITION and route invariant CONDITION through each App gate."
  (let ((entries
         (copy-sequence (appkit-resource--acquisition-leases acquisition))))
    (appkit-resource--broker-retire acquisition t)
    (dolist (entry entries)
      (appkit-resource--post-coordinator entry 'fault condition))))

(defun appkit-resource--broker-start (acquisition)
  "Start physical ACQUISITION and validate its cancellation capability."
  (let* ((broker (appkit-resource--acquisition-broker acquisition))
         (token (appkit-resource--acquisition-token acquisition))
         capability completed-p condition)
    (setf (appkit-resource--acquisition-state acquisition) 'active
          (appkit-resource--broker-active-count broker)
          (1+ (appkit-resource--broker-active-count broker)))
    (unwind-protect
        (condition-case err
            (setq capability
                  (funcall
                   (appkit-resource--acquisition-loader acquisition)
                   (list 'appkit-resource-context token)
                   (appkit-resource--acquisition-input acquisition)
                   (lambda (value)
                     (appkit-resource--broker-settle
                      acquisition token 'ready value))
                   (lambda (reason)
                     (appkit-resource--broker-settle
                      acquisition token 'failed reason)))
                  completed-p t)
          ((error quit)
           (setq condition err completed-p t)))
      (unless completed-p
        (appkit-resource--broker-retire acquisition t)))
    (when condition
      (appkit-resource--broker-fault acquisition condition))
    (unless condition
      (cond
       ((memq (appkit-resource--acquisition-state acquisition) '(ready failed))
        (when (appkit-cancellation-p capability)
          (when-let* ((cancel (appkit-cancellation-cancel capability)))
            (funcall cancel))))
       ((not (and (appkit-cancellation-p capability)
                  (functionp (appkit-cancellation-cancel capability))))
        (appkit-resource--broker-fault
         acquisition
         '(error "Resource loader returned invalid cancellation capability")))
       (t
        (setf (appkit-resource--acquisition-cancellation acquisition)
              capability))))))

(defun appkit-resource--broker-acquire (entry &optional reuse-only)
  "Acquire physical work for ENTRY.  With REUSE-ONLY, only attach to a match."
  (let* ((coordinator (appkit-resource--entry-coordinator entry))
         (demand (appkit-resource--entry-demand entry))
         (broker appkit-resource--broker)
         (identity (appkit-resource--broker-key coordinator demand))
         (existing (gethash identity (appkit-resource--broker-acquisitions broker))))
    (cond
     ((and existing
           (equal (appkit-resource--acquisition-input existing) (appkit-resource-demand-input demand))
           (eq (appkit-resource--acquisition-loader existing) (appkit-resource-demand-loader demand)))
      (push entry (appkit-resource--acquisition-leases existing))
      (setf (appkit-resource--entry-acquisition entry) existing)
      (when (memq (appkit-resource--acquisition-state existing) '(ready failed))
        (appkit-resource--post-coordinator
         entry (appkit-resource--acquisition-state existing)
         (if (eq (appkit-resource--acquisition-state existing) 'ready)
             (appkit-resource--acquisition-value existing)
           (appkit-resource--acquisition-reason existing))))
      t)
     (reuse-only nil)
     (existing
      (appkit-resource--post-coordinator
       entry 'fault (list 'error (format "Resource acquisition identity conflict: %S" identity))))
     (t
      (let ((acquisition
             (appkit-resource--acquisition-create
              :broker broker
              :identity identity
              :input (appkit-resource-demand-input demand)
              :loader (appkit-resource-demand-loader demand)
              :token (make-symbol "appkit-resource-acquisition-")
              :state 'new
              :leases (list entry))))
        (puthash identity acquisition
                 (appkit-resource--broker-acquisitions broker))
        (setf (appkit-resource--entry-acquisition entry) acquisition)
        (cond
         ((< (appkit-resource--broker-active-count broker)
             (appkit-resource--broker-max-active broker))
          (appkit-resource--broker-start acquisition))
         ((< (appkit-resource--broker-queue-count broker)
             (appkit-resource--broker-max-queued broker))
          (let ((cell (list acquisition)))
            (if (appkit-resource--broker-queue-tail broker)
                (setcdr (appkit-resource--broker-queue-tail broker) cell)
              (setf (appkit-resource--broker-queue-head broker) cell))
            (setf (appkit-resource--broker-queue-tail broker) cell
                  (appkit-resource--broker-queue-count broker)
                  (1+ (appkit-resource--broker-queue-count broker))
                  (appkit-resource--acquisition-queued-p acquisition) t)))
         (t
          (appkit-resource--broker-retire acquisition nil)
          (appkit-resource--post-coordinator entry 'failed 'capacity))))))))

(defun appkit-resource--release-entry (entry)
  "Release logical ENTRY and its physical acquisition lease."
  (let* ((coordinator (appkit-resource--entry-coordinator entry))
         (pending (appkit-resource--pending-state coordinator))
         (key (appkit-resource--entry-key entry))
         (completion (and pending
                          (gethash key (appkit-resource--pending-completions pending)))))
    (when (and completion
               (eq entry (appkit-resource--coordinator-delivery-entry completion)))
      (remhash key (appkit-resource--pending-completions pending))))
  (when-let* ((acquisition (appkit-resource--entry-acquisition entry)))
    (setf (appkit-resource--acquisition-leases acquisition)
          (delq entry (appkit-resource--acquisition-leases acquisition))
          (appkit-resource--entry-acquisition entry) nil)
    (unless (appkit-resource--acquisition-leases acquisition)
      (appkit-resource--broker-retire acquisition t))))

(defun appkit-resource--surface-interests (coordinator surface)
  "Return SURFACE's interest table in COORDINATOR, or nil."
  (gethash surface (appkit-resource--coordinator-interests coordinator)))

(defun appkit-resource--interested-surfaces (entry)
  "Return live Surfaces currently interested in ENTRY."
  (let ((coordinator (appkit-resource--entry-coordinator entry)) surfaces)
    (maphash
     (lambda (surface table)
       (when (and (gethash (appkit-resource--entry-key entry) table)
                  (appkit-surface-live-p surface))
         (push surface surfaces)))
     (appkit-resource--coordinator-interests coordinator))
    surfaces))

(defun appkit-resource--notify-surface (coordinator surface keys)
  "Post resource KEYS to interested SURFACE using one pending wake."
  (when (and (appkit-surface--owns-host-p surface)
             (appkit-app-live-p (appkit-surface-app surface)))
    (let* ((pending (appkit-resource--pending-state coordinator t))
           (surfaces (appkit-resource--pending-surfaces pending))
           (extra-keys (gethash surface surfaces)))
      (if extra-keys
          (dolist (key keys)
            (puthash key t extra-keys))
        (puthash surface (make-hash-table :test #'equal) surfaces)
        (let* ((loop (appkit-surface-loop surface))
               (incarnation (appkit-loop-incarnation loop))
               (outcome
                (appkit-loop--post-control-addressed
                 loop
                 (appkit-resource--surface-delivery-create
                  :coordinator coordinator
                  :surface surface
                  :incarnation incarnation
                  :keys keys)
                 incarnation)))
          (when (eq outcome 'full)
            (appkit-loop--enter-fault
             loop '(error "Resource Surface delivery lane is full") nil)))))))

(defun appkit-resource--commit-completion (app delivery)
  "Commit App companion DELIVERY and notify interested Surfaces."
  (let* ((coordinator (appkit-resource--coordinator-delivery-coordinator delivery))
         (entry (appkit-resource--coordinator-delivery-entry delivery)))
    (when (and (eq coordinator (appkit-app-resource-coordinator app))
               (eq coordinator (appkit-resource--entry-coordinator entry))
               (eq (appkit-resource--coordinator-delivery-token delivery)
                   (appkit-resource--entry-token entry))
               (appkit-resource--entry-current-p entry))
      (when (eq (appkit-resource--coordinator-delivery-status delivery) 'fault)
        (let ((condition (appkit-resource--coordinator-delivery-payload delivery)))
          (if (consp condition)
              (signal (car condition) (cdr condition))
            (error "Invalid Resource coordinator fault: %S" condition))))
      (let ((status (appkit-resource--coordinator-delivery-status delivery))
            (payload (appkit-resource--coordinator-delivery-payload delivery)))
        (setf (appkit-resource--entry-state entry)
              (if (eq status 'ready)
                  (appkit-resource--state-create
                   :status 'ready
                   :value payload
                   :reason nil)
                (appkit-resource--state-create
                 :status 'failed
                 :value nil
                 :reason payload)))
        (dolist (surface (appkit-resource--interested-surfaces entry))
          (appkit-resource--notify-surface
           coordinator surface (list (appkit-resource--entry-key entry))))
        t))))

(defun appkit-resource-consume-coordinator-delivery (app delivery)
  "Commit DELIVERY and its coalesced completions without domain revisions."
  (let* ((coordinator (appkit-resource--coordinator-delivery-coordinator delivery))
         (pending (appkit-resource--pending-state coordinator))
         (completions (and pending
                           (appkit-resource--pending-completions pending))))
    (when (and (eq coordinator (appkit-app-resource-coordinator app))
               (appkit-resource--coordinator-alive-p coordinator))
      (when pending
        (setf (appkit-resource--pending-completions pending)
              (make-hash-table :test #'equal)
              (appkit-resource--pending-coordinator-wake-p pending) nil))
      (unless (and completions
                   (gethash (appkit-resource--entry-key
                             (appkit-resource--coordinator-delivery-entry delivery))
                            completions))
        (appkit-resource--commit-completion app delivery))
      (when completions
        (maphash (lambda (_key completion)
                   (appkit-resource--commit-completion app completion))
                 completions))
      t)))

(defun appkit-resource-consume-surface-delivery (surface delivery)
  "Return one resource-only Renderer request for current SURFACE DELIVERY."
  (let* ((coordinator (appkit-resource--surface-delivery-coordinator delivery))
         (pending (appkit-resource--pending-state coordinator))
         (surfaces (and pending (appkit-resource--pending-surfaces pending)))
         (extra-keys (and surfaces (gethash surface surfaces)))
         (interests (appkit-resource--surface-interests coordinator surface))
         (mapper
          (appkit-generated-renderer-resource-request
           (appkit-surface-renderer surface))))
    (when (and (eq surface (appkit-resource--surface-delivery-surface delivery))
               (= (appkit-resource--surface-delivery-incarnation delivery)
                  (appkit-loop-incarnation (appkit-surface-loop surface)))
               (eq coordinator
                   (appkit-app-resource-coordinator
                    (appkit-surface-app surface))))
      (when surfaces (remhash surface surfaces))
      (when (and interests (functionp mapper))
        (let (keys)
          (dolist (key (appkit-resource--surface-delivery-keys delivery))
            (when (and (gethash key interests)
                       (not (and extra-keys (gethash key extra-keys))))
              (push key keys)))
          (when extra-keys
            (maphash (lambda (key _present)
                       (when (gethash key interests) (push key keys)))
                     extra-keys))
          (when keys
            (with-current-buffer (appkit-surface-buffer surface)
              (funcall mapper (nreverse keys)))))))))

(defun appkit-resource-app-state (app key)
  "Return the state of KEY in APP's resource coordinator, or nil if released.
Renderers should use `appkit-resource-state' for their Surface's interests."
  (when-let* ((coordinator (appkit-app-resource-coordinator app))
              (entry (gethash key (appkit-resource--coordinator-entries coordinator))))
    (appkit-resource--entry-state entry)))

(defun appkit-resource-state (surface key)
  "Return presentation resource state for SURFACE and KEY, or nil."
  (when (appkit-surface-live-p surface)
    (when-let* ((app (appkit-surface-app surface))
                (coordinator (appkit-app-resource-coordinator app))
                (table (appkit-resource--surface-interests coordinator surface))
                (interest (gethash key table))
                (entry (gethash key (appkit-resource--coordinator-entries coordinator)))
                ((or (not (appkit-resource--projected-interest-p interest))
                     (eq (appkit-resource--projected-interest-demand interest)
                         (appkit-resource--entry-demand entry)))))
      (appkit-resource--entry-state entry))))

(defun appkit-resource--validate-interest-update (update)
  "Return validated resource interest UPDATE."
  (unless (appkit-resource-interest-update-p update)
    (signal 'wrong-type-argument
            (list 'appkit-resource-interest-update-p update)))
  (unless (memq (appkit-resource-interest-update-mode update)
                '(unchanged replace))
    (error "Invalid resource interest mode: %S"
           (appkit-resource-interest-update-mode update)))
  (when (eq (appkit-resource-interest-update-mode update) 'unchanged)
    (when (appkit-resource-interest-update-entries update)
      (error "Unchanged resource interest cannot carry entries")))
  update)

(defun appkit-resource--projected-count (table)
  "Count ready interests kept offscreen in TABLE."
  (cl-loop for interest being the hash-values of table
           count (appkit-resource--projected-interest-p interest)))

(defun appkit-resource-keep-ready-rows (surface result matches-p)
  "Keep ready files or presentations already seen by SURFACE in RESULT.
MATCHES-P receives the original demand and a previously interested row key.
Return non-nil only while that exact source is still part of the projection.
This never starts a loader or preserves a pending or failed request.  Keep the
most recently visible values within the App's separate offscreen budget."
  (let* ((coordinator (appkit-app-resource-coordinator (appkit-surface-app surface)))
         (previous (appkit-resource--surface-interests coordinator surface))
         (update (appkit-render-result-resource-interest-update result)))
    (when (and previous update
               (eq (appkit-resource-interest-update-mode update) 'replace))
      (let ((visible (make-hash-table :test #'equal))
            (now (float-time))
            (limit (appkit-resource--coordinator-max-entries coordinator))
            held)
        (maphash (lambda (owner table)
                   (unless (eq owner surface)
                     (cl-decf limit (appkit-resource--projected-count table))))
                 (appkit-resource--coordinator-interests coordinator))
        (dolist (interest (appkit-resource-interest-update-entries update))
          (puthash (appkit-resource-interest-key interest) t visible))
        (maphash
         (lambda (key prior)
           (when-let* (((not (gethash key visible)))
                       (entry (gethash key (appkit-resource--coordinator-entries coordinator)))
                       ((eq (appkit-resource-state-status (appkit-resource--entry-state entry)) 'ready))
                       (demand (appkit-resource--entry-demand entry))
                       ((eq (appkit-resource-demand-cache-policy demand) 'while-interested))
                       ((or (not (appkit-resource--projected-interest-p prior))
                            (eq demand (appkit-resource--projected-interest-demand prior))))
                       (prior-rows (if (appkit-resource--projected-interest-p prior)
                                       (appkit-resource-interest-row-keys prior) prior))
                       (rows (seq-filter (lambda (row) (funcall matches-p demand row)) prior-rows)))
             (push (make-appkit-resource--projected-interest
                    :key key :row-keys rows :demand demand
                    :last-visible (if (appkit-resource--projected-interest-p prior)
                                      (appkit-resource--projected-interest-last-visible prior)
                                    now))
                   held)))
         previous)
        (when (> (length held) limit)
          (setq held (take limit (sort held :key #'appkit-resource--projected-interest-last-visible
                                       :reverse t))))
        (when held
          (setq result
                (appkit-render-result-create
                 :resource-demands (appkit-render-result-resource-demands result)
                 :resource-interest-update
                 (appkit-resource-interest-update-create
                  :mode 'replace
                  :entries (append (appkit-resource-interest-update-entries update) held))))))))
  result)

(defun appkit-resource--prepare-interest-table (coordinator surface entries)
  "Validate SURFACE ENTRIES and return their unique resource-key table."
  (unless (appkit-resource--proper-bounded-list-p
           entries (+ (appkit-resource--coordinator-max-interests coordinator)
                      (appkit-resource--coordinator-max-entries coordinator)))
    (error "Surface resource interest limit exceeded"))
  (let ((table (make-hash-table :test #'equal)))
    (dolist (interest entries table)
      (unless (and (appkit-resource-interest-p interest)
                   (appkit-resource-interest-key interest)
                   (appkit-resource--proper-bounded-list-p
                    (appkit-resource-interest-row-keys interest)
                    (appkit-resource--coordinator-max-interests coordinator))
                   (appkit-resource-interest-row-keys interest))
        (error "Invalid resource interest: %S" interest))
      (when (gethash (appkit-resource-interest-key interest) table)
        (error "Duplicate resource interest key: %S"
               (appkit-resource-interest-key interest)))
      (puthash (appkit-resource-interest-key interest)
               (if (appkit-resource--projected-interest-p interest)
                   interest (copy-sequence (appkit-resource-interest-row-keys interest)))
               table))
    (let ((total (hash-table-count table))
          (held (appkit-resource--projected-count table)))
      (maphash
       (lambda (owner owner-table)
         (unless (eq owner surface)
           (cl-incf total (hash-table-count owner-table))
           (cl-incf held (appkit-resource--projected-count owner-table))))
       (appkit-resource--coordinator-interests coordinator))
      (when (or (> held (appkit-resource--coordinator-max-entries coordinator))
                (> (- total held) (appkit-resource--coordinator-max-interests coordinator)))
        (error "App resource interest limit exceeded")))
    table))

(defun appkit-resource--replace-interests (coordinator surface table)
  "Replace SURFACE interests with TABLE and wake new settled resources."
  (let ((previous (appkit-resource--surface-interests coordinator surface))
        settled)
    (if (= (hash-table-count table) 0)
        (remhash surface (appkit-resource--coordinator-interests coordinator))
      (puthash surface table
               (appkit-resource--coordinator-interests coordinator)))
    (when-let* ((pending (appkit-resource--pending-state coordinator))
                (keys (gethash surface (appkit-resource--pending-surfaces pending))))
      (maphash (lambda (key _present)
                 (unless (gethash key table) (remhash key keys)))
               keys))
    (maphash
     (lambda (key _rows)
       (unless (and previous (gethash key previous))
         (when-let* ((entry (gethash key (appkit-resource--coordinator-entries coordinator)))
                     ((memq (appkit-resource-state-status
                             (appkit-resource--entry-state entry)) '(ready failed))))
           (push key settled))))
     table)
    (when settled
      (appkit-resource--notify-surface coordinator surface settled))
    table))

(defun appkit-resource--interested-keys (coordinator &optional surface replacement)
  "Collect all owned keys, using REPLACEMENT for SURFACE when supplied."
  (let ((keys (make-hash-table :test #'equal)))
    (cl-flet ((collect (key rows)
                (if (not (appkit-resource--projected-interest-p rows))
                    (puthash key t keys)
                  (when-let* (((not (gethash key keys)))
                              (entry (gethash key (appkit-resource--coordinator-entries coordinator)))
                              (demand (appkit-resource--projected-interest-demand rows))
                              ((eq demand (appkit-resource--entry-demand entry))))
                    (puthash key demand keys)))))
      (maphash (lambda (owner table)
                 (unless (and replacement (eq owner surface))
                   (maphash #'collect table)))
               (appkit-resource--coordinator-interests coordinator))
      (when replacement (maphash #'collect replacement)))
    keys))

(defun appkit-resource--keep-demand-p (demand interests)
  "Return non-nil when DEMAND should exist for the committed INTERESTS."
  (or (not (eq (appkit-resource-demand-cache-policy demand) 'while-interested))
      (let ((owner (gethash (appkit-resource-demand-key demand) interests)))
        (or (eq owner t) (eq owner demand)))))

(defun appkit-resource--replace-entries (coordinator releases installs &optional surface interest-table)
  "Replace RELEASES with INSTALLS and transfer leases for shared acquisitions.
Commit SURFACE's INTEREST-TABLE before invoking loader or cleanup callbacks."
  (let ((table (appkit-resource--coordinator-entries coordinator))
        queued remaining fresh conditions)
    (dolist (entry releases)
      (remhash (appkit-resource--entry-key entry) table)
      ;; Free departing queue slots before canceling an active transport can
      ;; advance the broker and start a loader whose last observer just left.
      (if (when-let* ((work (appkit-resource--entry-acquisition entry)))
            (appkit-resource--acquisition-queued-p work))
          (push entry queued)
        (push entry remaining)))
    (unwind-protect
        (progn
          (dolist (demand installs)
            (let* ((key (appkit-resource-demand-key demand))
                   (entry (appkit-resource--entry-create
                           :coordinator coordinator :key key :input (appkit-resource-demand-input demand)
                           :demand demand :state (appkit-resource--state-create :status 'pending)
                           :token (make-symbol "appkit-resource-entry-"))))
              (puthash key entry table)
              ;; Take over matching work before dropping its outgoing logical key.
              (unless (and releases (appkit-resource--broker-acquire entry t))
                (push entry fresh))))
          (when interest-table
            (appkit-resource--replace-interests coordinator surface interest-table)))
      (appkit--run-cleanup-items
       (nconc queued remaining) #'appkit-resource--release-entry
       (lambda (condition) (push condition conditions))))
    (dolist (entry (nreverse fresh))
      (when (appkit-resource--entry-current-p entry)
        (appkit-resource--broker-acquire entry)))
    (when conditions
      (setq conditions (nreverse conditions))
      (appkit--warn-cleanup-conditions (cdr conditions) 'appkit-resource)
      (signal (caar conditions) (cdar conditions)))))

(defun appkit-resource--retiring-entries (coordinator interests &optional demands)
  "Return entries that lose their last interest or whose input will be replaced."
  (let (releases)
    (maphash
     (lambda (key entry)
       (let ((demand (and demands (gethash key demands))))
         (when (or (and demand (not (equal (appkit-resource-demand-input demand)
                                           (appkit-resource--entry-input entry))))
                   (not (appkit-resource--keep-demand-p (appkit-resource--entry-demand entry)
                                                        interests)))
           (push entry releases))))
     (appkit-resource--coordinator-entries coordinator))
    releases))

(defun appkit-resource--prepare-demands (coordinator demands interest-table interests)
  "Validate the complete update and return (INSTALLS RELEASES) for COORDINATOR.
INTEREST-TABLE is the updating Surface's replacement, if any.  INTERESTS
contains the keys that will still have an owner across all Surfaces."
  (unless (appkit-resource--proper-bounded-list-p
           demands (appkit-resource--coordinator-max-entries coordinator))
    (error "App resource demand limit exceeded"))
  (let ((seen (make-hash-table :test #'equal))
        (entries (appkit-resource--coordinator-entries coordinator))
        installs)
    (dolist (demand demands)
      (setq demand (appkit-resource--validate-demand demand))
      (let* ((key (appkit-resource-demand-key demand))
             (existing (gethash key entries))
             (prior (and existing (appkit-resource--entry-demand existing))))
        (when (gethash key seen)
          (error "Duplicate resource demand key: %S" key))
        (puthash key demand seen)
        (if (and prior (equal (appkit-resource--entry-input existing)
                              (appkit-resource-demand-input demand)))
            (unless (and (eq (appkit-resource-demand-loader prior) (appkit-resource-demand-loader demand))
                         (equal (appkit-resource-demand-acquisition-identity prior)
                                (appkit-resource-demand-acquisition-identity demand))
                         (eq (or (appkit-resource-demand-sharing-policy prior) 'app-private)
                             (or (appkit-resource-demand-sharing-policy demand) 'app-private))
                         (eq (or (appkit-resource-demand-cache-policy prior) 'retain)
                             (or (appkit-resource-demand-cache-policy demand) 'retain)))
              (error "Resource demand contract changed for key %S" key))
          (when (appkit-resource--keep-demand-p demand interests)
            (push demand installs)))))
    (when interest-table
      (maphash
       (lambda (key _row-keys)
         (unless (or (gethash key seen) (gethash key entries))
           (error "Resource interest has no demand or retained entry: %S"
                  key)))
       interest-table))
    (let ((releases (appkit-resource--retiring-entries coordinator interests seen))
          (projected 0))
      (maphash (lambda (_key interest)
                 (unless (eq interest t) (cl-incf projected)))
               interests)
      (when (> (- (+ (hash-table-count entries) (length installs)) (length releases) projected)
               (appkit-resource--coordinator-max-entries coordinator))
        (error "App resource entry limit exceeded"))
      (list (nreverse installs) releases))))

(defun appkit-resource-commit-render-result (surface result)
  "Commit successful Renderer companion RESULT for SURFACE."
  (when result
    (unless (appkit-render-result-p result)
      (error "Renderer returned invalid companion result: %S" result))
    (let* ((app (appkit-surface-app surface))
           (coordinator (and app (appkit-app-resource-coordinator app)))
           (demands (appkit-render-result-resource-demands result))
           (update (appkit-render-result-resource-interest-update result))
           interest-table)
      (unless coordinator
        (error "Resource demands require an App-owned Surface"))
      (when update
        (setq update (appkit-resource--validate-interest-update update))
        (when (eq (appkit-resource-interest-update-mode update) 'replace)
          (setq interest-table
                (appkit-resource--prepare-interest-table
                 coordinator surface
                 (appkit-resource-interest-update-entries update)))))
      (when (or demands interest-table)
        (pcase-let* ((interests (appkit-resource--interested-keys coordinator surface interest-table))
                     (`(,installs ,releases)
                      (appkit-resource--prepare-demands coordinator demands interest-table interests)))
          (appkit-resource--replace-entries coordinator releases installs surface interest-table)))
      t)))

(defun appkit-resource-detach-surface (surface)
  "Remove every presentation interest owned by SURFACE."
  (when-let* ((app (appkit-surface-app surface))
              (coordinator (appkit-app-resource-coordinator app)))
    (remhash surface (appkit-resource--coordinator-interests coordinator))
    (when-let* ((pending (appkit-resource--pending-state coordinator)))
      (remhash surface (appkit-resource--pending-surfaces pending)))
    (appkit-resource--replace-entries
     coordinator (appkit-resource--retiring-entries
                  coordinator (appkit-resource--interested-keys coordinator)) nil)))

(defun appkit-resource-coordinator-stop (coordinator)
  "Stop COORDINATOR and release every logical resource lease."
  (when (and (appkit-resource--coordinator-p coordinator)
             (appkit-resource--coordinator-alive-p coordinator))
    (let (entries)
      (setf (appkit-resource--coordinator-alive-p coordinator) nil)
      (maphash (lambda (_key entry) (push entry entries))
               (appkit-resource--coordinator-entries coordinator))
      (clrhash (appkit-resource--coordinator-interests coordinator))
      (remhash coordinator appkit-resource--pending-by-coordinator)
      (appkit-resource--replace-entries coordinator entries nil)
      t)))

(cl-defstruct (appkit-resource-presentation
               (:constructor appkit-resource--presentation-create))
  "Acquired SOURCE with lazily memoized presentation variants."
  source
  variants)

(defun appkit-resource-presentation-create (source release)
  "Wrap SOURCE in a Resource value with shared presentation variants.
RELEASE receives each retained variant after the broker's final interest
detaches.  Network acquisition and consumer ownership remain in the broker."
  (let ((presentation (appkit-resource--presentation-create
                       :source source
                       :variants (make-hash-table :test #'equal))))
    (appkit-resource-value-create
     :value presentation
     :release (lambda ()
                (maphash (lambda (_key value) (funcall release value))
                         (appkit-resource-presentation-variants presentation))
                (clrhash (appkit-resource-presentation-variants presentation))))))

(defun appkit-resource-presentation-get (presentation variant constructor)
  "Return PRESENTATION's VARIANT, constructing it once from its source.
CONSTRUCTOR receives the acquired source.  Nil results are not retained,
so an unavailable decoder or display can recover on a later render."
  (let ((cache (appkit-resource-presentation-variants presentation)))
    (or (gethash variant cache)
        (when-let* ((value (funcall constructor
                                    (appkit-resource-presentation-source presentation))))
          (puthash variant value cache)))))

(cl-defun appkit-resource-rows-result
    (rows visible-keys &key (budget 64) result)
  "Combine visible ROWS' demands with RESULT within one shared BUDGET.
ROWS is an ordered alist of (ROW-KEY . DEMANDS); earlier demands have
priority.  RESULT's existing replacement interests retain priority.
VISIBLE-KEYS may be t to include all rows; nil BUDGET disables truncation.
Resource keys and interested rows are deduplicated in the returned result."
  (let ((visible (make-hash-table :test #'equal))
        (demands (make-hash-table :test #'equal))
        (interests (make-hash-table :test #'equal))
        (update (and result (appkit-render-result-resource-interest-update result)))
        order)
    (unless (eq visible-keys t)
      (dolist (key visible-keys) (puthash key t visible)))
    (cl-labels ((include (key row demand)
                  (when (or (gethash key interests) (null budget)
                            (< (hash-table-count interests) budget))
                    (unless (gethash key interests) (push key order))
                    (cl-pushnew row (gethash key interests) :test #'equal)
                    (when demand
                      (let ((existing (gethash key demands)))
                        (when (and existing (not (equal existing demand)))
                          (error "Rows disagree on resource demand %S" key))
                        (unless existing (puthash key demand demands)))))))
      (when update
        (unless (eq (appkit-resource-interest-update-mode update) 'replace)
          (error "Combining row resources requires replacement interests"))
        (dolist (entry (appkit-resource-interest-update-entries update))
          (dolist (row (appkit-resource-interest-row-keys entry))
            (include (appkit-resource-interest-key entry) row nil))))
      (when result
        (dolist (demand (appkit-render-result-resource-demands result))
          (when (gethash (appkit-resource-demand-key demand) interests)
            (puthash (appkit-resource-demand-key demand) demand demands))))
      (dolist (entry rows)
        (when (or (eq visible-keys t) (gethash (car entry) visible))
          (dolist (demand (cdr entry))
            (unless (appkit-resource-demand-p demand)
              (error "Row contains invalid resource demand: %S" demand))
            (include (appkit-resource-demand-key demand) (car entry) demand)))))
    (appkit-render-result-create
     :resource-demands (delq nil (mapcar (lambda (key) (gethash key demands))
                                         (nreverse order)))
     :resource-interest-update
     (appkit-resource-interest-update-create
      :mode 'replace
      :entries (mapcar (lambda (key)
                         (appkit-resource-interest-create
                          :key key
                          :row-keys (nreverse (gethash key interests))))
                       (hash-table-keys interests))))))

(provide 'appkit-resource)

;;; appkit-resource.el ends here
