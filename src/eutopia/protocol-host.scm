;;; eutopia-protocol-host — the control plane an external party may use.
;;;
;;; Written from docs/reference/protocol-host.md. The host owns one mapping, offers the eight
;;; operations over it, and is a client of a session backend for everything the data plane
;;; carries. It speaks no protocol: an adapter translates one into these operations.

(define-module (eutopia protocol-host)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:use-module (ice-9 format)
  #:use-module (ice-9 threads)
  #:use-module (eutopia cordis)
  #:export (make-protocol-host host-restart
            ensure-session new-session prompt cancel close-session list-sessions
            delete-session rewind fork select-model history trajectory models pressure usage queue jobs-reading
            skills-catalogue mcp-servers schedule-list approval-preset
            project-list project-create project-move project-row-of
            mapping-affiliation
            config-describe config-set
            host-mapping mapping-internal mapping-created mapping-activity
            host-session-live?
            host-adapters register-adapter! find-adapter
            make-adapter register-ui-client! ui-client? adapter? adapter-id
            host-protocol-state turn-terminal?
            session-id? session-id-value session-model-selection default-model-selection
            model-selection? model-selection-provider model-selection-model model-selection-reasoning
            set-prompt-hook! turn-result? token-stream? turn-result-state
            host-claim host-release! host-claim-of host-claim-refusal?
            make-connections connections?
            connections-attach! connections-detach! connections-attached
            connections-request connections-settle!
            host-attach! host-detach! host-attached host-request host-settle!
            host-answerer host-wire-payload current-turn-session
            host-claim-refusal-session host-claim-refusal-holder host-claim-refusal-since
            host-claim-refusal-message
            component-provides component-version protocol-host-effect-body
            protocol-host-service
            make-session-backend-from-source new-store store-load-once!))

;;; ---------------------------------------------------------------------------
;;; The mapping
;;; ---------------------------------------------------------------------------
;;;
;;; "The host owns one durable mapping." It is the host's own store, keyed by the two things a
;;; caller knows, and it holds what the harness knows. The session's own storage is never read:
;;; a backend that kept its sessions elsewhere works unchanged.

(define-record-type <mapping>
  ;; protocol.md §Session list: a state is `blank`, `running`, `idle`, or `archived` (a
  ;; set-aside session). Archived is a fact about the session's place in the list, not about
  ;; whether its record exists — `session-close` releases the session and keeps the record,
  ;; so the released session is the archived one. It lives on the mapping row beside the
  ;; affiliation because the record is never rewritten for it.
  (make-mapping internal created activity affiliation archived)
  mapping?
  (internal mapping-internal)
  (created  mapping-created)
  (activity mapping-activity)
  ;; protocol.md §Projects: the project this session belongs to, by identity, or #f when it
  ;; belongs to none. "None is a real affiliation — the session is in the list, ungrouped —
  ;; rather than a missing value a surface has to guess about." The affiliation is the
  ;; caller's act and lives here, not in the session's record.
  (affiliation mapping-affiliation)
  ;; #t once the session was closed (archived), #f while it is in the default list.
  (archived mapping-archived))

;; A row in the mapping, with the fields FIELDS names replaced: FIELDS is alternating
;; keys and values (mapping-with row 'activity (current-time)).
(define (mapping-with row . fields)
  (define (get key fallback)
    (let loop ((f fields))
      (cond ((or (null? f) (null? (cdr f))) fallback)
            ((eq? (car f) key) (cadr f))
            (else (loop (cddr f))))))
  (make-mapping (get 'internal (mapping-internal row))
                (get 'created (mapping-created row))
                (get 'activity (mapping-activity row))
                (get 'affiliation (mapping-affiliation row))
                (get 'archived (mapping-archived row))))

(define (mapping-archived? row)
  "Whether ROW's session is archived (released by session-close, record kept)."
  (and row (mapping-archived row) #t))

(define (mapping-key protocol external)
  (cons protocol external))

;; A store is a hash table, and optionally the file it is written to: the host owns one
;; durable mapping, and "a restart restores it without an upstream format" (protocol-host.md).
;; With a path, every write is flushed and a fresh store on the same path starts from the
;; file — which is what a restart is.
;;
;; `path` may be a string or a thunk: the effect body runs before the program has provided
;; its home, so a path that comes from the context is read when it is first needed.

(define (new-store . fields)
  (let* ((p (let ((f (and (pair? fields) (car fields)))) (and f (cdr (assq 'path f)))))
         (h (make-hash-table)))
    (vector 'store h p #f)))   ; table, path, loaded?

;; protocol.md §Projects: a project is an entity of its own, so it is kept in its own store —
;; one file, read back whole, the same way the mapping is. It is not a row of the session
;; mapping: a project exists whether or not any session belongs to it, and a mapping row is a
;; fact about one session.
(define (store-hash s) (vector-ref s 1))
(define (store-path s)
  (let ((p (vector-ref s 2)))
    (if (procedure? p) (p) p)))

(define (mapping-ref store protocol external)
  (store-load-once! store)
  (hash-ref (store-hash store) (mapping-key protocol external)))

(define (mapping-set! store protocol external row)
  (store-load-once! store)
  (hash-set! (store-hash store) (mapping-key protocol external) row)
  (store-flush! store)
  row)

(define (mapping-drop! store protocol external)
  (hash-remove! (store-hash store) (mapping-key protocol external))
  (store-flush! store))

(define-record-type <model-selection>
  (make-model-selection provider model reasoning)
  model-selection?
  (provider model-selection-provider)
  (model model-selection-model)
  (reasoning model-selection-reasoning))

(define (default-model-selection)
  "The deployment's default: no provider, because nothing chose one for this session."
  (make-model-selection #f #f #f))

(define-record-type <session-id>
  (make-session-id value selection)
  session-id?
  (value session-id-value)
  (selection session-model-selection))

(define (session-id-of id) (session-id-value id))

(define (row->data protocol external row)
  "One mapping row as data: what `write` keeps and `read` restores."
  (let ((sid (mapping-internal row)))
    (list protocol external
          (session-id-value sid)
          (let ((sel (session-model-selection sid)))
            (list (model-selection-provider sel)
                  (model-selection-model sel)
                  (model-selection-reasoning sel)))
          (mapping-created row)
          (mapping-activity row)
          ;; the affiliation, or #f: a store written before projects existed has no seventh
          ;; column, and a session that belongs to no project is exactly that
          (mapping-affiliation row)
          ;; the archived flag, or #f: a store written before archiving existed has no
          ;; eighth column, and a session that was never closed is exactly that
          (and (mapping-archived row) #t))))

(define (store-flush! s)
  "Write the table to the store's path, whole: an old file or a new one, never half."
  (let ((p (store-path s)))
    (when p
      (let ((rows (hash-map->list (lambda (k v) (row->data (car k) (cdr k) v))
                                  (store-hash s))))
        (let ((dir (dirname p)))
          (unless (file-exists? dir)
            (catch #t (lambda () (mkdir dir #o700)) (lambda (k . a) #f))))
        (let ((tmp (string-append p ".tmp")))
          (call-with-output-file tmp
            (lambda (port) (write rows port) (newline port) (force-output port)))
          (rename-file tmp p))))))


;;; A turn result is a value, and a token stream is a different value. The distinction is the
;;; contract's, so it is made of types rather than of a field that could be forgotten.
(define (store-load-once! s)
  "Load the file into the table the first time the path is known, then never again.

   Each row is data, not a record: (protocol external value selection created activity) —
   a record does not survive `write`, and what is restored has to be a value the host can
   use, not a printed one."
  (unless (vector-ref s 3)
    (let ((p (store-path s)))
      (when (and p (file-exists? p))
        (catch #t
          (lambda ()
            (let* ((port (open-input-file p))
                   (doc (read port)))
              (close-port port)
              (for-each
               (lambda (row)
                 (let* ((protocol (list-ref row 0))
                        (external (list-ref row 1))
                        (value (list-ref row 2))
                        (sel (list-ref row 3))
                        (created (list-ref row 4))
                        (activity (list-ref row 5))
                        ;; a row written before projects existed has no seventh column:
                        ;; belonging to no project is what an absent one means
                        (affiliation (and (> (length row) 6) (list-ref row 6)))
                        ;; a row written before archiving existed has no eighth column:
                        ;; a session never closed is not archived
                        (archived (and (> (length row) 7) (list-ref row 7) #t))
                        (sid (make-session-id value
                                              (if (pair? sel)
                                                  (make-model-selection (list-ref sel 0)
                                                                        (list-ref sel 1)
                                                                        (list-ref sel 2))
                                                  (default-model-selection)))))
                   (hash-set! (store-hash s) (cons protocol external)
                              (make-mapping sid created activity affiliation archived))))
               doc)))
          (lambda (k . a) #f))))
    (when (store-path s) (vector-set! s 3 #t))))


(define-record-type <turn-result>
  (make-turn-result state content)
  turn-result?
  (state turn-result-state)
  (content turn-result-content))

;;; "Resolves at the turn's terminal state, not at the first token." A turn result is always
;;; terminal, because the control plane only ever receives a whole turn.
(define (turn-terminal? result) (turn-result? result))

(define-record-type <token-stream>
  (make-token-stream session)
  token-stream?
  (session token-stream-session))

;;; ---------------------------------------------------------------------------
;;; The host
;;; ---------------------------------------------------------------------------

;;; ---------------------------------------------------------------------------
;;; Attached connections and the request round trip (session-ownership.md)
;;; ---------------------------------------------------------------------------
;;;
;;; "A `session/request` the host sent to the attached connections may be answered by any of
;;; them that was sent it." Who is attached is a property of the session, not of any wire
;;; format, so it lives here beside the claims: the host admits a turn, so the host knows
;;; which connections are watching it. A wire component translates its protocol into these
;;; calls and owns only the encoding.
;;;
;;; An attached connection is a record the wire owns; the host treats it as opaque and asks it
;;; to WRITE a request (a procedure of `(id kind payload)`) and to settle an id->answer map.

(define-record-type <connections>
  (%make-connections table pending next-id)
  connections?
  (table connections-table)          ; session-id -> list of (id writer)
  (pending connections-pending)      ; request-id -> pending record
  (next-id connections-next-id set-connections-next-id!))

(define-record-type <pending>
  (%make-pending mutex condvar answer remaining session recipients)
  pending?
  (session pending-session)
  (recipients pending-recipients)
  (mutex pending-mutex)
  (condvar pending-condvar)
  (answer pending-answer set-pending-answer!)
  (remaining pending-remaining set-pending-remaining!))

(define (make-connections)
  "A fresh attach table and request map."
  (%make-connections (make-hash-table) (make-hash-table) 0))

(define (connections-attach! c session-id connection)
  "Register CONNECTION (a pair whose car is its id, its cdr the writer) on SESSION-ID."
  ;; Opening already attaches the writer. A subsequent history attach must
  ;; not give the same connection a second vote on each human request.
  (let ((others (remove (lambda (old) (equal? (car old) (car connection)))
                        (connections-attached c session-id))))
    (hash-set! (connections-table c) session-id (cons connection others))))

(define (connections-detach! c session-id connection-id)
  "A connection that ended is no longer attached. Any pending request that named it as a
   recipient counts that recipient as disconnected, so the request cannot wait forever for a
   connection that has gone away."
  (let ((now (remove (lambda (x) (equal? (car x) connection-id))
                     (or (hash-ref (connections-table c) session-id) '()))))
    (if (null? now)
        (hash-remove! (connections-table c) session-id)
        (hash-set! (connections-table c) session-id now))
    (for-each
     (lambda (row)
       (let ((id (car row)) (p (cdr row)))
         (when (and (equal? (pending-session p) session-id)
                    (find (lambda (recipient)
                            (equal? (car recipient) connection-id))
                          (pending-recipients p)))
           (connections-settle! c id #f))))
     (hash-map->list (lambda (id p) (cons id p))
                      (connections-pending c)))))

(define (connections-attached c session-id)
  "The connections attached to SESSION-ID now."
  (or (hash-ref (connections-table c) session-id) '()))

(define (connections-settle! c id answer)
  "An answer (or a decline, ANSWER = #f) for request ID from one recipient. The first non-#f
answer wins; when every recipient declined, the request is settled as unanswered."
  (let ((p (hash-ref (connections-pending c) id)))
    (when p
      (with-mutex (pending-mutex p)
        (cond
         ((or (pending-answer p) (zero? (pending-remaining p))) #t)
         (answer (set-pending-answer! p answer))
         (else (set-pending-remaining! p (- (pending-remaining p) 1))))
        (when (or (pending-answer p) (<= (pending-remaining p) 0))
          (signal-condition-variable (pending-condvar p)))
        #t))))

(define (connections-request c session-id kind payload write!)
  "Send a request to every connection attached to SESSION-ID and wait for the first answer.

   WRITE! is the wire's own: (write! id kind payload connection). The host owns who is
   attached and the round trip; what a frame looks like is the wire's. Answers #f when every
   recipient declined or disconnected — the request is not re-sent to a connection that
   attaches later."
  (let* ((recipients (connections-attached c session-id))
         (id (string-append "req-" (number->string (+ 1 (connections-next-id c))))))
    (set-connections-next-id! c (+ 1 (connections-next-id c)))
    (if (null? recipients)
        #f
        (let ((p (%make-pending (make-mutex) (make-condition-variable) #f (length recipients) session-id recipients)))
          (hash-set! (connections-pending c) id p)
          (for-each (lambda (conn) (write! id kind payload conn)) recipients)
          (with-mutex (pending-mutex p)
            (let loop ()
              (unless (or (pending-answer p) (<= (pending-remaining p) 0))
                (wait-condition-variable (pending-condvar p) (pending-mutex p))
                (loop))))
          (hash-remove! (connections-pending c) id)
          ;; The original recipient set is fixed even if another tab attaches.
          (for-each (lambda (conn)
                      (let ((cb (and (list? conn) (= (length conn) 4)
                                  (procedure? (cadddr conn)) (cadddr conn))))
                        (when cb (catch 'system-error
                          (lambda () (cb conn id session-id)) (lambda _ #f)))))
                    recipients)
          (pending-answer p)))))

(define-record-type <host>
  (%make-host store backend adapters clients hook claims attachments projects)
  host?
  (store host-store)
  (backend host-backend)
  (adapters host-adapters set-host-adapters!)
  (clients host-clients set-host-clients!)
  (hook host-prompt-hook set-host-prompt-hook!)
  ;; The session claims: (session-id . holder) pairs, runtime state only — not part of any
  ;; record, gone when the connection that holds one ends (session-ownership.md).
  (claims host-claims set-host-claims!)
  ;; Who is attached to each session, and the requests waiting on an answer
  ;; (session-ownership.md: the host owns the claims and the request round trip).
  (attachments host-attachments)
  ;; protocol.md §Projects: the projects this deployment holds. Its own store, because a
  ;; project is an entity rather than a fact about one session.
  (projects host-projects))

(define (set-prompt-hook! h hook)
  "Replace what `prompt` does, so a caller can observe which path a cancel takes. It is not a
place to implement a prompt."
  (set-host-prompt-hook! h hook)
  h)

;; protocol.md §Projects: the project store is the host's own, read through the accessor the
;; <host> record defines — so these come after that record, not before it.
(define (project-store h) (host-projects h))
(define (project-table h) (store-hash (project-store h)))


(define* (make-protocol-host #:key backend (store (new-store)))
  "A host over BACKEND and STORE. Two hosts built over one store are the same mapping seen
twice, which is what a restart is."
  (unless backend
    (error "protocol-host: a host needs a session backend"))
  (%make-host store backend '() '() #f '() (make-connections)
              (new-store (list (cons 'path
                                     (lambda ()
                                       (let ((p (store-path store)))
                                         (and p (string-append (dirname p) "/projects.scm")))))))))

;;; "The host performs no protocol's work": it holds no wire-format state at all, and says so
;;; with an empty list rather than by leaving the question unanswered.
(define (host-protocol-state h) '())

(define (host-restart h)
  "The same mapping, a fresh host. Nothing upstream is touched."
  (%make-host (host-store h) (host-backend h) '() '() (host-prompt-hook h) '() (make-connections)
              (host-projects h)))

(define (host-attach! h session-id connection)
  "Attach a connection to a session (session-ownership.md: attaching is not writing)."
  (connections-attach! (host-attachments h) session-id connection)
  session-id)

(define (host-detach! h session-id connection-id)
  "Detach a connection that ended."
  (connections-detach! (host-attachments h) session-id connection-id)
  session-id)

(define (host-attached h session-id)
  "Who is attached to SESSION-ID now."
  (connections-attached (host-attachments h) session-id))

(define (host-request h session-id kind payload write!)
  "Ask every attached connection and wait for the first answer, or #f."
  (connections-request (host-attachments h) session-id kind payload write!))

(define (host-wire-payload value)
  "A request payload as plain wire data: symbol keys and values become strings, an alist
becomes an object, a list becomes an array. The host owns what a request is; the wire owns
how it is written, and this is the one conversion between the two."
  (cond ((symbol? value) (symbol->string value))
        ((and (list? value) (pair? value)
              (every (lambda (p) (and (pair? p)
                                      (or (symbol? (car p)) (string? (car p)))))
                     value))
         (map (lambda (p)
                (cons (if (symbol? (car p)) (symbol->string (car p)) (car p))
                      (host-wire-payload (cdr p))))
              value))
        ;; guile-json writes a list as an object and a vector as an array: an array is a
        ;; vector on the way out
        ((list? value) (list->vector (map host-wire-payload value)))
        (else value)))

;; The session whose turn is running, bound while the backend prompt call is in progress.
;; A component that asks a human (approval, ask-user) is called from inside that turn, so the
;; answerer can resolve the session without being told it.
(define current-turn-session (make-parameter #f))

(define (host-answerer h session-id write!)
  "An answerer over a session's attached connections, for the components that ask a human.

   eutopia-approval's `approval-await` takes an answerer — a procedure of one request answering
   allow-once / allow-always / refuse, or absent. eutopia-tool-ask-user's `ask-once` takes one
   answering an answer value, skipped, timed-out, or no-answer. Both map onto the same round
   trip: a `session/request` sent to every connection attached to SESSION-ID
   (session-ownership.md). This is the bridge — the host owns the connections, so the host
   hands the customer the procedure that asks them.

   Called with no arguments it is a question; called with a request it is an approval when the
   request names an operation. SESSION-ID #f means the session whose turn is running:
   `prompt` binds `current-turn-session` around the backend call, so one answerer serves every
   session the deployment opens.

   WRITE! is the wire's: (write! id kind payload connection). An approval answers with the
   option key (a string on the wire) as a symbol; nobody answering is `absent`, which
   approval-await turns into a refusal by absence (approval.md). A question answers what the
   surface said, `skipped` when it skipped, `timed-out` when nobody took it."
  (lambda args
    (let* ((request (and (pair? args) (car args)))
           (approval? (and (pair? request) (pair? (assq 'operation request))))
           (sid (or session-id (current-turn-session)))
           (kind (if approval? 'approval 'question))
           (answer (and sid (host-request h sid kind request write!))))
      (cond
       ((not answer) (if approval? 'absent 'timed-out))
       (approval? (if (string? answer) (string->symbol answer) answer))
       (else answer)))))

(define (host-settle! h id answer)
  "Settle a pending request with an answer from one recipient."
  (connections-settle! (host-attachments h) id answer))

;;; The backend is a list of (operation . procedure), the shape every surface of this harness
;;; uses. Asking for an operation it does not carry is a construction failure rather than a
;;; silent no-op: a host without `prompt` cannot serve a prompt.
(define (backend-op h name)
  (let ((p (assq name (host-backend h))))
    (unless p
      (error "protocol-host: the backend has no" name))
    (cdr p)))

(define (backend-create! h selection)
  ((backend-op h 'open) selection))

(define (host-session-live? h id)
  "Whether the session ID names is still live in the backend."
  (backend-live? h id))

(define (backend-live? h id)
  ((backend-op h 'live?) (if (session-id? id) (session-id-value id) id)))

;;; ---------------------------------------------------------------------------
;;; The eight operations
;;; ---------------------------------------------------------------------------

(define (row-or-create! h protocol external create?)
  (let* ((store (host-store h))
         (row (mapping-ref store protocol external)))
    (cond
     ((and row (backend-live? h (mapping-internal row)))
      row)
     ((and row (not create?))
      row)
     (else
      (let* ((id (backend-create! h '()))
             (created (current-time)))
        (mapping-set! store protocol external
                      (make-mapping (make-session-id id (default-model-selection)) created created #f #f)))))))

(define* (ensure-session h protocol external #:optional selection)
  "\"Resumes when the key is mapped, creates otherwise.\" A mapped key whose session is no
longer live creates a new one, because the map says which session this key names and the
backend says whether that session still exists."
  (let* ((store (host-store h))
         (row (mapping-ref store protocol external)))
    (cond
     ((and row (backend-live? h (mapping-internal row)))
      (mapping-set! store protocol external (mapping-with row 'activity (current-time)))
      (mapping-internal row))
     (else
      (let* ((id (backend-create! h (or selection '())))
             (created (current-time))
             (fresh (make-mapping (make-session-id id (default-model-selection)) created created #f #f)))
        (mapping-set! store protocol external fresh)
        (mapping-internal fresh))))))

(define (new-session h protocol)
  "A session that has not existed before: always a fresh one, and its own identifier is what
the caller names it by from then on. protocol.md §Session: `session-new` allocates a session
identifier; it does not resume one. The mapping keeps its row so the session stays listed."
  (let* ((id (backend-create! h '()))
         (created (current-time))
         (fresh (make-mapping (make-session-id id (default-model-selection)) created created #f #f)))
    (mapping-set! (host-store h) protocol id fresh)
    (mapping-internal fresh)))

;;; ---------------------------------------------------------------------------
;;; Projects (protocol.md §Projects)
;;; ---------------------------------------------------------------------------
;;;
;;; "A project is an entity of its own, and a session belongs to one by a relation rather than
;;; by carrying a name." The project roster lives in its own store — a project exists whether
;;; or not a session belongs to it — and the relation lives on the session's mapping row, so
;;; nothing about the session's record changes when it moves.

(define (project-row? row)
  "One project as the wire carries it: an identity, the name a person reads, and an optional
   description (protocol.md §Projects)."
  (and (list? row) (assq 'id row) (assq 'name row)))

(define (project-store-flush! h)
  "Write the project roster whole: an old file or a new one, never half."
  (let* ((s (project-store h))
         (p (store-path s)))
    (when p
      (let ((rows (map (lambda (v) v) (hash-map->list (lambda (k v) v) (project-table h)))))
        (let ((dir (dirname p)))
          (unless (file-exists? dir)
            (catch #t (lambda () (mkdir dir #o700)) (lambda (k . a) #f))))
        (let ((tmp (string-append p ".tmp")))
          (call-with-output-file tmp
            (lambda (port) (write (sort rows (lambda (a b) (< (project-seq a) (project-seq b)))) port)
                    (newline port) (force-output port)))
          (rename-file tmp p))))))

(define (project-seq row) (let ((p (assq 'seq row))) (if p (cdr p) 0)))

(define (project-load-once! s)
  "Load the project file the first time the path is known, then never again."
  (unless (vector-ref s 3)
    (let ((p (store-path s)))
      (when (and p (file-exists? p))
        (catch #t
          (lambda ()
            (let* ((port (open-input-file p))
                   (doc (read port)))
              (close-port port)
              (for-each (lambda (row)
                          (when (project-row? row)
                            (hash-set! (store-hash s) (cdr (assq 'id row)) row)))
                        doc)))
          (lambda (k . a) #f))))
    (when (store-path s) (vector-set! s 3 #t))))

(define (project-list h)
  "The projects this deployment holds, in the order they were created (protocol.md §Projects)."
  (project-load-once! (project-store h))
  (list (cons 'items
              (list->vector
               (map (lambda (row) (project-row-of h (cdr (assq 'id row))))
                    (sort (hash-map->list (lambda (k v) v) (project-table h))
                          (lambda (a b) (< (project-seq a) (project-seq b)))))))))

(define (project-find h id)
  "The project ID names, or #f."
  (project-load-once! (project-store h))
  (let ((p (and id (hash-ref (project-table h) id)))) p))

(define (project-name-taken? h name)
  (let ((rows (hash-map->list (lambda (k v) v) (project-table h))))
    (and (find (lambda (row) (equal? (cdr (assq 'name row)) name)) rows) #t)))

(define (project-create h name description)
  "Make a project and answer it (protocol.md §Projects). A name already taken is refused rather
   than overwritten."
  (when (or (not (string? name)) (string=? name ""))
    (error "protocol-host: a project needs a name"))
  (when (project-name-taken? h name)
    (error "protocol-host: a project by that name is already held" name))
  (let* ((seq (length (hash-map->list (lambda (k v) v) (project-table h))))
         (id (format #f "p~a" (+ seq 1)))
         (row (append (list (cons 'id id) (cons 'name name) (cons 'seq seq))
                      (if description (list (cons 'description description)) '()))))
    (hash-set! (project-table h) id row)
    (project-store-flush! h)
    ;; the wire carries { id, name, description? }: the sequence orders the roster and is not
    ;; a field a surface reads (protocol.md §Projects)
    (project-row-of h id)))

(define (project-row-of h id)
  "The row the wire carries for project ID: identity, name, optional description — not the
   sequence the store keeps for ordering."
  (let ((row (project-find h id)))
    (and row
         (append (list (cons 'id (cdr (assq 'id row)))
                       (cons 'name (cdr (assq 'name row))))
                 (let ((d (assq 'description row))) (if d (list d) '()))))))

(define (project-move h protocol external project)
  "Put a session in a project, or in none (protocol.md §Projects). Moving is the caller's act:
   nothing about the session's record changes, because the affiliation is not in the record.
   Naming a project that does not exist is refused. A project of `#f` or the empty string is
   'belongs to none'."
  (let* ((project (cond ((not project) #f)
                        ((and (string? project) (string=? project "")) #f)
                        ;; an empty <project/> element reaches here as the empty list
                        ((null? project) #f)
                        (else project)))
         (row (mapping-ref (host-store h) protocol external)))
    (when (and project (not (project-find h project)))
      (error "protocol-host: no project by that identity" project))
    (when row
      (mapping-set! (host-store h) protocol external (mapping-with row 'affiliation project))
      'ok)))

(define (host-mapping h protocol external)
  "The row the key names, or #f."
  (mapping-ref (host-store h) protocol external))

(define (touch! h protocol external)
  (let ((row (mapping-ref (host-store h) protocol external)))
    (when row
      (mapping-set! (host-store h) protocol external (mapping-with row 'activity (current-time))))))

;;; ---------------------------------------------------------------------------
;;; Session ownership (session-ownership.md)
;;; ---------------------------------------------------------------------------
;;;
;;; One session has one writer at a time, and a writer is held for a turn: the claim begins
;;; when a turn is admitted and ends when the turn reaches its terminal state, is cancelled,
;;; or the connection that holds it goes away. Attaching is not writing — any number of
;;; observers attach, and an idle session has no writer, so whichever connection asks first
;;; gets the turn. A claim is runtime state: it is not part of any record.

(define-record-type <claim-refusal>
  (make-claim-refusal session holder since message)
  host-claim-refusal?
  (session host-claim-refusal-session)
  (holder host-claim-refusal-holder)
  (since host-claim-refusal-since)
  (message host-claim-refusal-message))

(define (claim-holder-of h session)
  "The (holder . since) pair the session's claim carries, or #f."
  (let ((p (assq session (host-claims h))))
    (and p (cdr p))))

(define (host-claim h session holder)
  "Try to take the session for HOLDER. Answers #t when taken (or already held by HOLDER —
  re-entrancy, not a second writer), a <claim-refusal> when another holder has it.

  A claim that cannot be proven free is not free: an unreadable claim table refuses."
  (let ((held (claim-holder-of h session)))
    (cond
     ((not held)
      (set-host-claims! h (cons (cons session (cons holder (current-time))) (host-claims h)))
      #t)
     ((eq? (car held) holder)
      #t)
     (else
      (make-claim-refusal session (car held) (cdr held)
                          (format #f "this session is being written by ~a (since ~a); another connection has it — observe it there, or take it over"
                                  (car held) (cdr held)))))))

(define (host-release! h session holder)
  "Release SESSION's claim when HOLDER is the one that holds it. A claim another holder took
  over is left alone."
  (let ((held (claim-holder-of h session)))
    (when (and held (eq? (car held) holder))
      (set-host-claims! h (remove (lambda (p) (eq? (car p) session)) (host-claims h))))
    #t))

(define (host-claim-of h session)
  "What `host-claim` recorded for SESSION: (holder . since), or #f when the session is idle."
  (claim-holder-of h session))

(define (prompt h session-id text . options)
  "\"A turn result, resolving at the turn's terminal state.\" The host wraps what the backend
answered: a control operation returns a value, never a stream.

   The turn is admitted under a claim (session-ownership.md): a second writer is refused
   with the holder named, and the claim is released when the turn ends. HOLDER comes from
   the options alist when the caller has one — an adapter's connection is the natural
   holder — and defaults to `direct`, the in-process caller. The same holder re-entering
   is not a second writer."
  (let* ((options (if (null? options) '() (car options)))
         ;; protocol.md §Models: the session's own model choice travels with the turn, so
         ;; the backend calls the model the session selected. A session that has made no
         ;; choice carries none, and the deployment's configured model stays in force.
         (selection (session-model-selection session-id))
         (options (append
                   (if (model-selection-model selection)
                       (append
                        (list (cons 'model (model-selection-model selection)))
                        (if (model-selection-reasoning selection)
                            (list (cons 'reasoning (model-selection-reasoning selection)))
                            '()))
                       '())
                   options))
         (holder (or (let ((p (and (list? options) (assq 'holder options))))
                       (and p (cdr p)))
                     'direct))
         (claim (host-claim h (session-id-value session-id) holder)))
    (if (host-claim-refusal? claim)
        claim
        (dynamic-wind
          (lambda () #t)
          (lambda ()
            (let* ((hook (host-prompt-hook h))
                   (state (parameterize ((current-turn-session (session-id-value session-id)))
                            (if hook
                                (hook h session-id text options)
                                ((backend-op h 'prompt) (session-id-value session-id) text options)))))
              (make-turn-result state text)))
          (lambda () (host-release! h (session-id-value session-id) holder))))))

;; Stop only the requesting turn's waits. A withdrawn request has no
;; answer, even if a late approval arrives before the worker wakes up.
(define (withdraw-requests! h session)
  (let* ((pending (connections-pending (host-attachments h)))
         (waits (hash-map->list (lambda (key p) p) pending)))
    (for-each
     (lambda (p)
       (when (equal? session (pending-session p))
         (with-mutex (pending-mutex p)
           (set-pending-remaining! p 0)
           (signal-condition-variable (pending-condvar p)))))
     waits)))

(define (cancel h session-id . options)
  "Cancel the turn SESSION-ID is running. Cancelling is a write on the session, so it needs
   the turn claim: the holder cancels its own turn; another connection is refused with the
   holder named. A session nobody is writing has nothing to cancel."
  (let* ((options (if (null? options) '() (car options)))
         (holder (or (let ((p (and (list? options) (assq 'holder options))))
                       (and p (cdr p)))
                     'direct))
         (held (claim-holder-of h (session-id-value session-id))))
    (if (and held (not (eq? (car held) holder)))
        (make-claim-refusal (session-id-value session-id) (car held) (cdr held)
                            (format #f "this session is being written by ~a (since ~a); only that connection can cancel its turn" (car held) (cdr held)))
        (let* ((sid (session-id-value session-id))
               (state ((backend-op h 'cancel) sid)))
          ;; The loop must see 'stopped before an unanswered tool returns.
          (when (and held (memq state '(done cancelled)))
            (withdraw-requests! h sid))
          state))))

;; protocol.md §Session list: `archived` is a state of the session in the list — set aside
;; by session-close, record kept — not a statement that the record is gone. The flag lives
;; on every mapping row that names this internal id (a session is addressed by the id its
;; opener was answered, which is the mapping's own key).
(define (archive-by-id! h sid flag)
  "Set SID's archived flag to FLAG on every mapping row that names it."
  (store-load-once! (host-store h))
  (for-each
   (lambda (key)
     (let ((row (hash-ref (store-hash (host-store h)) key)))
       (when (and row (equal? (session-id-value (mapping-internal row)) sid))
         (mapping-set! (host-store h) (car key) (cdr key)
                       (mapping-with row 'archived flag)))))
   (hash-map->list (lambda (k v) k) (store-hash (host-store h)))))

(define (close-session h session-id)
  "\"History is kept\" — the session is released and its record stays on disk (protocol.md
§Session: Close). A closed session is the archived one in the list: the flag is written on
its mapping row and the backend closes it, and the row can be read back as archived after
a restart because it is flushed with the mapping."
  (let ((sid (session-id-value session-id)))
    (archive-by-id! h sid #t)
    (catch #t (lambda () ((backend-op h 'close) sid)) (lambda (k . a) 'closed))))

(define (list-sessions h protocol . all)
  "\"The caller's own protocol by default.\" A session summary is a mapping row."
  (store-load-once! (host-store h))
  (let ((want-all (if (null? all) #f (car all))))
    (let loop ((keys (hash-map->list (lambda (k v) k) (store-hash (host-store h))))
               (out '()))
      (cond ((null? keys) (reverse out))
            ((and (not want-all) (not (eq? (car (car keys)) protocol)))
             (loop (cdr keys) out))
            (else
             (let* ((row (hash-ref (store-hash (host-store h)) (car keys)))
                    (entry (list (cons 'protocol (car (car keys)))
                                 (cons 'external (cdr (car keys)))
                                 (cons 'internal (mapping-internal row))
                                 (cons 'created (mapping-created row))
                                 (cons 'activity (mapping-activity row))
                                 ;; protocol.md §Projects: the affiliation, or absent when
                                 ;; the session belongs to none
                                 (if (mapping-affiliation row)
                                     (cons 'project (mapping-affiliation row))
                                     (cons 'project #f))
                                 ;; protocol.md §Session list: archived is a state of the
                                 ;; session in the list — set aside by session-close, the
                                 ;; record kept; the flag is on the mapping row.
                                 (cons 'archived (and (mapping-archived row) #t))
                                 ;; protocol.md §Session list: the model in force for the
                                 ;; session, or #f when the session has made no choice and
                                 ;; the deployment's default is in force.
                                 (let ((sel (session-model-selection (mapping-internal row))))
                                   (cons 'selection
                                         (if (model-selection-model sel)
                                             (list (cons 'provider (model-selection-provider sel))
                                                   (cons 'model (model-selection-model sel))
                                                   (cons 'reasoning (model-selection-reasoning sel)))
                                             #f))))))
               (loop (cdr keys) (cons entry out))))))))

(define (delete-session h protocol external)
  "\"Deletion is idempotent\" — a sweeper may call it without checking first."
  (let ((row (mapping-ref (host-store h) protocol external)))
    (when row
      (catch #t (lambda () ((backend-op h 'delete) (session-id-value (mapping-internal row)))) (lambda _ #t))
      (mapping-drop! (host-store h) protocol external))
    #t))

(define (rewind h protocol external at text)
  "\"The caller's key now maps to the branch.\" AT is the entry id of the user input being
acted on, and TEXT is the new input; the branch is where the caller's key now points and the
old session stays addressable, archived, by the id the answer carries.

   A caller whose key IS the session's own identifier — the direct wire addresses a session
   by its own id — keeps naming the branch by the new id it was answered; the old session
   keeps its identifier and stays in the list, archived."
  (let* ((row (mapping-ref (host-store h) protocol external))
         (previous (and row (mapping-internal row)))
         (id (if (assq 'rewind (host-backend h))
                 ((backend-op h 'rewind) (session-id-value previous) at text)
                 (backend-create! h '())))
         (created (current-time))
         ;; The old session gets a row under its own identifier below. When the caller's key
         ;; already IS that identifier, mapping the key to the branch would overwrite that
         ;; row and the old session would drop out of the list rather than be set aside; the
         ;; branch is keyed by its own identifier instead, which is what the answer names it.
         (branch-key (if (and previous (equal? external (session-id-value previous)))
                         id
                         external)))
    ;; protocol.md §Fork and rewind: "The old session is archived, not deleted. It stays
    ;; readable and can be found again; the list hides it by default." The caller's key now
    ;; names the branch, so the session the key named before gets a row of its own, under
    ;; its own identifier, carrying the archived flag — without that row the overwrite below
    ;; would drop the old session from the list altogether rather than set it aside.
    (when previous
      (let ((old-id (session-id-value previous)))
        (mapping-set! (host-store h) protocol old-id
                      (make-mapping (make-session-id old-id (default-model-selection))
                                    (or (and row (mapping-created row)) created)
                                    (or (and row (mapping-activity row)) created)
                                    (and row (mapping-affiliation row))
                                    #t))))
    (mapping-set! (host-store h) protocol branch-key
                  (make-mapping (make-session-id id (default-model-selection)) created created #f #f))
    (list (cons 'session (make-session-id id (default-model-selection)))
          (cons 'previous previous))))

(define (fork h protocol external at)
  "Branch a session at a completed turn: a new session whose record keeps every entry before AT.
The source session is unchanged, and the caller's key still names it — a fork is a new session
the interface opens as a new tab, not a replacement for the current one."
  (let* ((row (mapping-ref (host-store h) protocol external))
         (source (and row (mapping-internal row)))
         (id (if (assq 'fork (host-backend h))
                 ((backend-op h 'fork) (session-id-value source) at)
                 (error "protocol-host: the backend has no fork")))
         (created (current-time)))
    ;; the branch is a session of its own: a mapping row under its own identifier, so
    ;; session-list names it and a later call addresses it
    (mapping-set! (host-store h) protocol id
                  (make-mapping (make-session-id id (default-model-selection)) created created #f #f))
    (list (cons 'session (make-session-id id (default-model-selection)))
          (cons 'previous source))))

(define (history h session-id cursor limit order)
  "One page of the session's projected history. CURSOR is opaque; LIMIT defaults to 100 and
is capped at 500; ORDER is `latest` (the default) or `oldest`. A stale cursor answers
`reset`."
  (let ((cap (min (or limit 100) 500))
        (ord (or order 'latest)))
    (unless (memq ord '(latest oldest))
      (error "protocol-host: history order is latest or oldest" ord))
    ((backend-op h 'history) (session-id-value session-id) cursor cap ord)))

(define (models h)
  "The models the deployment offers: each with its own description."
  (if (assq 'models (host-backend h))
      ((backend-op h 'models))
      '()))

;; protocol.md §Trajectory: one page of the record's own entries — the ledger, not the
;; projection. Same paging rules as history (cursor opaque, limit capped at 500, order latest
;; or oldest), and a backend that carries no record answers an empty page rather than an error.
(define (trajectory h session-id cursor limit order)
  "One page of the record's own entries. CURSOR is opaque; LIMIT defaults to 100 and is capped
   at 500; ORDER is `latest` (the default) or `oldest`. A stale cursor answers `reset`."
  (let ((cap (min (or limit 100) 500))
        (ord (or order 'latest)))
    (unless (memq ord '(latest oldest))
      (error "protocol-host: trajectory order is latest or oldest" ord))
    (if (assq 'trajectory (host-backend h))
        ((backend-op h 'trajectory) (session-id-value session-id) cursor cap ord)
        (list (cons 'items (vector)) (cons 'cursor #f) (cons 'has_more #f) (cons 'reset #f)))))

;;; protocol.md §Context pressure: the reading is the backend's, and a backend that carries
;;; none answers nothing. The reading is projected to the four fields the contract names: a
;;; meter also reports `positions` for the compaction policy, and that is the deployment's
;;; internal bookkeeping — the wire carries what the contract defines, not everything a
;;; component happens to compute ("a percentage with no source" cuts the other way too).
;;; A reading that does not carry all four is not passed on at all.

(define *pressure-fields* '(surface-tokens window fraction next-request-estimate))

(define (pressure-reading v)
  "V projected to the reading the contract defines, or #f when a field it names is missing."
  (and (list? v)
       (let ((fields (filter (lambda (p) (and (pair? p) (memq (car p) *pressure-fields*))) v)))
         (and (= (length fields) (length *pressure-fields*)) fields))))

(define (pressure h session-id)
  "What the session's next request will carry, and the window it is measured against
   (protocol.md §Context pressure). A backend with no reading, or a reading that does not
   carry the fields the contract names, answers nothing."
  (if (assq 'pressure (host-backend h))
      (let ((reading (catch #t
                      (lambda () ((backend-op h 'pressure) (session-id-value session-id)))
                      (lambda (k . a) #f))))
        (or (pressure-reading reading) '()))
      '()))

;; protocol.md §Usage: the totals the providers counted. `cache-read` and `output-speed` are
;; the optional fields — a provider that never mentions a prompt cache contributes no
;; `cache-read`, and a record with no completed call has no rate to measure; the answer
;; carries neither rather than a zero for each.
(define *usage-required-fields* '(prompt completion compactions))
(define *usage-optional-fields* '(cache-read output-speed))

(define (usage-totals v)
  "V projected to the totals the contract defines, or #f when a field it names is missing.

   `cache-read` and `output-speed` pass through when present and are dropped when absent: a
   total of zero for a field nobody counted, or a rate measured over nothing, would claim
   something the deployment did not."
  (and (list? v)
       (let* ((required (filter (lambda (p) (memq (car p) *usage-required-fields*)) v))
              (optional (filter (lambda (p) (memq (car p) *usage-optional-fields*)) v)))
         (and (= (length required) (length *usage-required-fields*))
              (append required optional)))))

(define (usage h session-id)
  "What the session's calls cost, as the providers counted (protocol.md §Usage). A backend
   that carries no usage accounting answers nothing: there is nothing to sum, and zeroes
   would look like a measurement."
  (if (assq 'usage (host-backend h))
      (let ((totals (catch #t
                     (lambda () ((backend-op h 'usage) (session-id-value session-id)))
                     (lambda (k . a) #f))))
        (or (usage-totals totals) '()))
      '()))

;; protocol.md §Queue: what is waiting in the session's inbox, read as it stands. Each item is
;; a mode paired with its text — the two modes that wait are `queue` and `steer`, and a caller
;; learns from the pair not only what is waiting but what happens when it is taken.
(define (queue h session-id)
  "What is waiting in the session's inbox, oldest first (protocol.md §Queue). A backend that
   keeps no inbox, or a session with no run, answers an empty list: nothing is waiting because
   nothing was submitted."
  (if (assq 'queue (host-backend h))
      (let ((waiting (catch #t
                     (lambda () ((backend-op h 'queue) (session-id-value session-id)))
                     (lambda (k . a) #f))))
        (if (list? waiting)
            ;; vector: wire-object unwraps a one-element list as the field's value itself, so
            ;; a single queued item would arrive flattened into the parent element. A vector
            ;; is always written as repeated <item> children, one or many.
            (list (cons 'items
                        (list->vector
                         (filter (lambda (item)
                                   (and (pair? item) (memq (car item) '(queue steer))
                                        (string? (cdr item))))
                                 waiting))))
            '()))
      '()))

;; protocol.md §Jobs: the background jobs the session owns, read as they stand. The answer is
;; the jobs component's roster (jobs.md §Listing) — the owner is a label on the registry, not
;; an entry in the record, so this is not a projection of the record.
(define (jobs-reading h session-id)
  "The jobs this session owns, newest first (protocol.md §Jobs). A backend that keeps no jobs,
   or a session that started none, answers an empty list: nothing is running because nothing
   was submitted."
  (if (assq 'jobs (host-backend h))
      (let ((rows (catch #t
                    (lambda () ((backend-op h 'jobs) (session-id-value session-id)))
                    (lambda (k . a) #f))))
        (if (list? rows)
            (list (cons 'items (list->vector (filter job-row? rows))))
            (list (cons 'items (vector)))))
      (list (cons 'items (vector)))))

(define (job-row? row)
  "One job as the wire carries it: an identity, a label and a state, with the outcome once it
   has finished (protocol.md §Jobs)."
  (and (pair? row)
       (assq 'id row)
       (assq 'label row)
       (memq (cdr (assq 'state row)) '(running finished))))

;; protocol.md §Skills: the skills the deployment offers, as name and summary. The catalogue
;; is the deployment's, not a session's — the method takes no session — and a deployment that
;; registers no provider answers an empty list rather than an error.
(define (skills-catalogue h)
  "The skills the deployment offers (protocol.md §Skills). Each entry is a name and the
   summary the model reads before deciding whether to load it; a body is not in the catalogue."
  (if (assq 'skills (host-backend h))
      (let ((entries (catch #t
                      (lambda () ((backend-op h 'skills)))
                      (lambda (k . a) #f))))
        (if (list? entries)
            (list (cons 'items (list->vector (filter skill-entry? entries))))
            (list (cons 'items (vector)))))
      (list (cons 'items (vector)))))

(define (skill-entry? entry)
  "One skill as the wire carries it: a name and a summary (protocol.md §Skills)."
  (and (pair? entry)
       (assq 'name entry)
       (assq 'summary entry)))

;; protocol.md §MCP servers: the servers the deployment declares, each with the name its tools
;; are namespaced under, its transport, where it is, what it offers, and whether it is
;; registered against the registry right now. Declared and connected are two different facts;
;; the roster says both rather than folding them together.
(define (mcp-servers h)
  "The MCP servers the deployment declares (protocol.md §MCP servers). A deployment that names
   no server answers an empty list rather than an error."
  (if (assq 'mcp (host-backend h))
      (let ((servers (catch #t (lambda () ((backend-op h 'mcp))) (lambda (k . a) #f)))
            (live (catch #t (lambda () ((backend-op h 'mcp-connected))) (lambda (k . a) '()))))
        (if (list? servers)
            (list (cons 'items
                        (list->vector
                         (map (lambda (c) (mcp-row c (and (list? live) (memq (mcp-name c) live))))
                              (filter mcp-connection? servers)))))
            (list (cons 'items (vector)))))
      (list (cons 'items (vector)))))

(define (mcp-name c)
  (mcp-field c 'name))

(define (mcp-connection? c)
  "A connection value: a tagged list carrying at least a name and a transport."
  (and (pair? c) (eq? (car c) 'mcp-connection)
       (assq 'name (cdr c)) (assq 'transport (cdr c))))

(define (mcp-field c key)
  "KEY's value in connection C. A field may be written `(key . value)` or `(key value)`;
   both read back the same, as everywhere else a value reaches this layer from a document."
  (let ((p (and (list? (cdr c)) (assq key (cdr c)))))
    (cond ((not p) #f)
          ((null? (cdr p)) #t)
          ((not (pair? (cdr p))) (cdr p))
          ((null? (cddr p)) (cadr p))
          (else (cdr p)))))

(define (mcp-row c connected?)
  "One connection as the wire carries it (protocol.md §MCP servers)."
  (let ((tools (mcp-field c 'tools))
        (resources (mcp-field c 'resources)))
    (append
     (list (cons 'name (let ((n (mcp-field c 'name))) (if (symbol? n) (symbol->string n) n)))
           (cons 'transport (let ((t (mcp-field c 'transport))) (if (symbol? t) (symbol->string t) t))))
     (let ((url (mcp-field c 'url)))
       (if url (list (cons 'url url)) '()))
     (list (cons 'tools (if (list? tools)
                            (map (lambda (t) (if (pair? t)
                                                 (let ((n (car t))) (if (symbol? n) (symbol->string n) n))
                                                 t))
                                 tools)
                            '()))
           (cons 'resources (if (list? resources) resources '()))
           (cons 'connected (and connected? #t))))))

;; protocol.md §Schedules: the schedules the deployment declares. A schedule knows when, not
;; what: it carries the work's names and no procedure. A deployment that declares none
;; answers an empty list rather than an error.
(define (schedule-list h)
  "The schedules the deployment declares (protocol.md §Schedules). Each carries when it is due
   and the names of the work it starts."
  (if (assq 'schedules (host-backend h))
      (let ((rows (catch #t (lambda () ((backend-op h 'schedules))) (lambda (k . a) #f))))
        (if (list? rows)
            (list (cons 'items (list->vector (filter schedule-row? rows))))
            (list (cons 'items (vector)))))
      (list (cons 'items (vector)))))

(define (schedule-row? row)
  "One schedule as the wire carries it: when it is due, and the work names it starts."
  (and (pair? row)
       (assq 'kind row)
       (assq 'when row)
       (assq 'work row)))

;; protocol.md §Approval: the approval preset the deployment runs. It is the deployment's
;; property, so it takes no session; a backend that runs none answers nothing, and a surface
;; draws no figure rather than a name nobody chose.
(define (approval-preset h)
  "The approval preset in force (protocol.md §Approval), or an empty answer when the
   deployment named none."
  (if (assq 'approval-preset (host-backend h))
      (let ((preset (catch #t (lambda () ((backend-op h 'approval-preset)))
                      (lambda (k . a) #f))))
        (cond ((symbol? preset) (list (cons 'preset (symbol->string preset))))
              ((string? preset) (list (cons 'preset preset)))
              (else '())))
      '()))

(define (config-describe h)
  "The deployment's configuration, as the data a surface shows (protocol.md §Configuration).

   A backend that carries no configuration answers (): the deployment has none to describe,
   which is not an error."
  (if (assq 'config-describe (host-backend h))
      ((backend-op h 'config-describe))
      '()))

(define (config-set h component field value)
  "Change one field of one component's configuration, and answer the field's new value.

   The write is the document's, whole and atomic (a deployment whose config-editor refuses the
   value leaves the document unchanged rather than half-written)."
  (if (assq 'config-set (host-backend h))
      ((backend-op h 'config-set) component field value)
      (error "protocol-host: the backend has no config-set")))

(define (select-model h session-id provider model . reasoning)
  "\"All three values are required\" — reasoning is optional: omitted, the deployment
default is used.

   The choice is the session's own (protocol.md §Models): it is recorded on the session's
   mapping row — where the session's identity lives — so it survives a restart and the
   session's summary can report it, and the backend is told so the session's later turns use
   it. A session that has made no choice carries no selection, and the deployment's default
   is in force."
  (let ((effort (if (null? reasoning) #f (car reasoning))))
    (unless (and provider model)
      (error "protocol-host: select-model needs a provider and a model"))
    ;; The mapping row is keyed by the protocol's own identifier here (the caller addressed
    ;; the session by its own id), so the selection is found by walking the rows for the
    ;; internal id the session-id names.
    (store-load-once! (host-store h))
    (let ((value (session-id-value session-id)))
      (when (assq 'select-model (host-backend h))
        ((backend-op h 'select-model) value provider model effort))
      (for-each
       (lambda (key)
         (let* ((row (hash-ref (store-hash (host-store h)) key)))
           (when (and row (equal? (session-id-value (mapping-internal row)) value))
             (let ((sid (mapping-internal row)))
               (mapping-set! (host-store h) (car key) (cdr key)
                             (mapping-with row
                                           'internal (make-session-id value
                                                                      (make-model-selection provider model effort))))))))
       (hash-map->list (lambda (k v) k) (store-hash (host-store h)))))
    'selected))

;;; ---------------------------------------------------------------------------
;;; Adapters and UI clients
;;; ---------------------------------------------------------------------------
;;;
;;; "A UI client attaches to the control plane directly; it is not an adapter." Both are
;;; registered, and only one of them translates a protocol.

(define-record-type <adapter>
  (make-adapter name) adapter?
  (name adapter-id))

(define-record-type <ui-client>
  (make-ui-client) ui-client?)

(define (register-adapter! h adapter)
  "\"Two adapters may be mounted at once\" — a protocol is a name, not a slot."
  (when (adapter? adapter)
    (let ((without (remove (lambda (a) (eq? (adapter-id a) (adapter-id adapter)))
                           (host-adapters h))))
      (set-host-adapters! h (cons adapter without))))
  adapter)

(define (find-adapter h name)
  (find (lambda (a) (eq? (adapter-id a) name)) (host-adapters h)))

(define (register-ui-client! h)
  "A UI client is not an adapter, and registering one leaves the adapter set empty."
  (let ((client (make-ui-client)))
    (set-host-clients! h (cons client (host-clients h)))
    client))

;;; ---------------------------------------------------------------------------
;;; The component
;;; ---------------------------------------------------------------------------

(define (component-provides) '(eutopia-protocol-host))
(define (component-version) "0.6.1")

(define (session-source-of ctx)
  "The sessions source, read from CTX when it is asked for.

   The program provides it on the root context after the assembly (program.md: a later
   release may hold a long-running harness behind a protocol surface), so the read is
   late: an effect body runs before the program's wiring and the source is not there yet."
  (let ((s (ctx-ref/unchecked ctx 'sessions #f)))
    (unless s
      (error "protocol-host: no sessions source on the context"))
    s))

(define (make-session-backend-from-source ctx)
  "A session backend over the sessions source in CTX.

   The source has five procedures — open, prompt, live?, close, resume. A session is
   whatever its open answered; an id this backend has not seen (a restart restored the
   mapping, not the cells) is resumed from the source, which loads the record the earlier
   process wrote. The seven operations the host expects; cancel, delete and select-model
   are no-ops."
  (let ((cells '()))
    ;; protocol.md §Transport: an id is a UTC date, an underscore and sixteen hex digits.
    ;; The session identifier is such an id: it names the session and is never reused.
    (define (fresh-id)
      (let* ((day (strftime "%Y%m%d" (gmtime (current-time))))
             (hex "0123456789abcdef"))
        (string->symbol
         (let loop ((n 16) (acc '()))
           (if (zero? n)
               (string-append day "_" (list->string acc))
               (loop (- n 1) (cons (string-ref hex (random 16)) acc)))))))
    (define (source) (session-source-of ctx))
    (define (op name) (cdr (assq name (source))))
    (define (forget id)
      (set! cells (filter (lambda (e) (not (eq? (car e) id))) cells)))
    (define (session-of id)
      "The session for ID: the cell, or the source's resume of the record it wrote."
      (let ((entry (assq id cells)))
        (or (and entry (cdr entry))
            (let ((resumed (catch #t
                             (lambda () ((op 'resume) id))
                             (lambda (k . a) #f))))
              (when resumed (set! cells (cons (cons id resumed) cells)))
              resumed))))
    (list
     (cons 'open (lambda (selection)
                   ;; the id the caller will address the session by; the source is handed
                   ;; it so its record on disk is named by that id (resume: <id>.scm)
                   (let ((id (fresh-id)))
                     (set! cells (cons (cons id ((op 'open) id)) cells))
                     id)))
     (cons 'live? (lambda (id)
                    (let ((s (session-of id)))
                      (and s ((op 'live?) s) #t))))
     (cons 'prompt (lambda (id text options)
                     (let* ((s (session-of id))
                            ;; input-modes.md: a mode travels with the message. A backend
                            ;; that takes one gets it; one that does not takes text alone.
                            (mode (let ((p (and (list? options) (assq 'mode options))))
                                    (and p (cdr p))))
                            ;; Attachment references travel with the user task. They are
                            ;; record data, not a second transport: keep them in the same
                            ;; options alist as the input mode.
                            (attachments (let ((p (and (list? options) (assq 'attachments options))))
                                           (and p (cdr p))))
                            ;; protocol.md §Models: the session's model choice travels with
                            ;; the prompt so the source's turn calls the model the session
                            ;; selected.
                            (model-choice (let ((p (and (list? options) (assq 'model options))))
                                            (and p (cdr p))))
                            (reasoning-choice (let ((p (and (list? options) (assq 'reasoning options))))
                                                (and p (cdr p))))
                            (prompt-options
                             (append (if (and mode (memq 'mode (map car (source))))
                                         (list (cons 'mode mode))
                                         '())
                                     (if (pair? attachments)
                                         (list (cons 'attachments attachments))
                                         '())
                                     (if model-choice
                                         (list (cons 'model model-choice))
                                         '())
                                     (if reasoning-choice
                                         (list (cons 'reasoning reasoning-choice))
                                         '())))
                            (rest (if (pair? prompt-options)
                                      (list prompt-options)
                                      '())))
                       (cond ((not s) 'closed)
                             ((not ((op 'live?) s)) 'closed)
                             (else
                              (let ((answer (apply (op 'prompt) s text rest)))
                                (if (and (pair? answer) (eq? (car answer) 'failed))
                                    'failed 'done)))))))
     (cons 'cancel (lambda (id)
                     ;; protocol.md §Session: a cancel stops the turn that is running and
                     ;; answers that it did. A source that carries a cancel does the work
                     ;; (the program's session source stops the loop and keeps the record);
                     ;; one that does not answers `unchanged` — nothing to cancel.
                     (let ((s (session-of id)))
                       (if (and s (memq 'cancel (map car (source))))
                           (catch #t (lambda () ((op 'cancel) s)) (lambda (k . a) 'unchanged))
                           'unchanged))))
     (cons 'close (lambda (id)
                    (let ((entry (assq id cells)))
                      (when entry ((op 'close) (cdr entry)) (forget id)))
                    'closed))
     (cons 'delete (lambda (id) (forget id) #t))
     (cons 'select-model (lambda (id provider model reasoning)
                           ;; protocol.md §Models: the choice is the session's own and the
                           ;; source that runs the session is told, so its later turns use
                           ;; it. A source that carries no select-model answers `unchanged`:
                           ;; the mapping still records the choice, which is all a
                           ;; deployment without per-session selection can honour.
                           (let ((s (session-of id)))
                             (if (and s (memq 'select-model (map car (source))))
                                 (catch #t (lambda () ((op 'select-model) s provider model reasoning))
                                          (lambda (k . a) 'unchanged))
                                 'unchanged))))
     ;; The 0.6.0 operations: the source the program provides carries them (eutopia's
     ;; program.md); a source that does not is a deployment without them, not an error.
     (cons 'history (lambda (id cursor limit order)
                      (let ((s (session-of id)))
                        (if (and s (memq 'history (map car (source))))
                            ((op 'history) s cursor limit order)
                            (list (cons 'items '()) (cons 'cursor #f)
                                  (cons 'has_more #f) (cons 'reset #f))))))
     (cons 'trajectory (lambda (id cursor limit order)
                         ;; protocol.md §Trajectory: the record's own entries. A source that
                         ;; keeps no record answers an empty page, not an error.
                         (let ((s (session-of id)))
                           (if (and s (memq 'trajectory (map car (source))))
                               (catch #t (lambda () ((op 'trajectory) s cursor limit order))
                                        (lambda (k . a)
                                          (list (cons 'items (vector)) (cons 'cursor #f)
                                                (cons 'has_more #f) (cons 'reset #f))))
                               (list (cons 'items (vector)) (cons 'cursor #f)
                                     (cons 'has_more #f) (cons 'reset #f))))))
     (cons 'fork (lambda (id at)
                   (let ((s (session-of id)))
                     (if (and s (memq 'fork (map car (source))))
                         ((op 'fork) s at)
                         (error "protocol-host: the session source has no fork")))))
     (cons 'rewind (lambda (id at text)
                     (let ((s (session-of id)))
                       (if (and s (memq 'rewind (map car (source))))
                           ((op 'rewind) s at text)
                           (error "protocol-host: the session source has no rewind")))))
     (cons 'models (lambda ()
                     ;; protocol.md §Models: the source the program provides carries the
                     ;; deployment's model list (its `models` config entry); a source that
                     ;; does not is a deployment that offers none.
                     (if (memq 'models (map car (source)))
                         (catch #t (lambda () ((op 'models))) (lambda (k . a) '()))
                         '())))
     (cons 'skills (lambda ()
                     ;; protocol.md §Skills: the source the program provides carries the
                     ;; deployment's skill catalogue; a source that does not is a deployment
                     ;; that offers none — an empty list, not an error.
                     (if (memq 'skills (map car (source)))
                         (catch #t (lambda () ((op 'skills))) (lambda (k . a) '()))
                         '())))
     (cons 'mcp (lambda ()
                  ;; protocol.md §MCP servers: the servers the deployment declares.
                  (if (memq 'mcp (map car (source)))
                      (catch #t (lambda () ((op 'mcp))) (lambda (k . a) '()))
                      '())))
     (cons 'mcp-connected (lambda ()
                            (if (memq 'mcp-connected (map car (source)))
                                (catch #t (lambda () ((op 'mcp-connected))) (lambda (k . a) '()))
                                '())))
     (cons 'schedules (lambda ()
                        ;; protocol.md §Schedules: the schedules the deployment declares.
                        (if (memq 'schedules (map car (source)))
                            (catch #t (lambda () ((op 'schedules))) (lambda (k . a) '()))
                            '())))
     (cons 'approval-preset (lambda ()
                              ;; protocol.md §Approval: the approval preset the deployment
                              ;; runs. A source that carries none is a deployment that named
                              ;; none — an absence, not an error, and never a name the
                              ;; backend made up.
                              (if (memq 'approval-preset (map car (source)))
                                  (catch #t (lambda () ((op 'approval-preset)))
                                    (lambda (k . a) #f))
                                  #f)))
     ;; protocol.md §Context pressure: the source carries the reading when it can compute one
     ;; (the token meter does); a source with no reading answers nothing rather than a number
     ;; measured against a limit that is not there.
     (cons 'pressure (lambda (id)
                       (let ((s (session-of id)))
                         (if (and s (memq 'pressure (map car (source))))
                             (catch #t (lambda () ((op 'pressure) s)) (lambda (k . a) '()))
                             '()))))
     ;; protocol.md §Usage: what the session's calls cost. A source that carries no usage
     ;; accounting answers nothing — there is nothing to sum.
     (cons 'usage (lambda (id)
                    (let ((s (session-of id)))
                      (if (and s (memq 'usage (map car (source))))
                          (catch #t (lambda () ((op 'usage) s)) (lambda (k . a) '()))
                          '()))))
     ;; protocol.md §Queue: what is waiting in the session's inbox. A source that keeps no
     ;; inbox answers nothing — an empty list, not an error.
     (cons 'queue (lambda (id)
                    (let ((s (session-of id)))
                      (if (and s (memq 'queue (map car (source))))
                          (catch #t (lambda () ((op 'queue) s)) (lambda (k . a) '()))
                          '()))))
     ;; protocol.md §Jobs: the background jobs this session owns. A source that keeps none
     ;; answers nothing — an empty list, not an error.
     (cons 'jobs (lambda (id)
                   (let ((s (session-of id)))
                     (if (and s (memq 'jobs (map car (source))))
                         (catch #t (lambda () ((op 'jobs) s)) (lambda (k . a) '()))
                         '()))))
     ;; protocol.md §Configuration: the deployment's configuration as data. A source that does
     ;; not carry one answers (): nothing to describe, not an error.
     (cons 'config-describe (lambda ()
                              (if (memq 'config-describe (map car (source)))
                                  (catch #t (lambda () ((op 'config-describe)))
                                           (lambda (k . a) '()))
                                  '())))
     (cons 'config-set (lambda (component field value)
                         (if (memq 'config-set (map car (source)))
                             ((op 'config-set) component field value)
                             (error "protocol-host: the session source has no config-set")))))))

(define (protocol-host-service host)
  "What a consumer of this component may call: the host itself, by the operations it offers."
  (list 'service
        (cons 'ensure-session (lambda (protocol external . rest)
                                (apply ensure-session host protocol external rest)))
        (cons 'new-session (lambda (protocol) (new-session host protocol)))
        (cons 'prompt (lambda (session-id . rest) (apply prompt host session-id rest)))
        (cons 'cancel (lambda (session-id . rest) (apply cancel host session-id rest)))
        (cons 'close (lambda (session-id) (close-session host session-id)))
        (cons 'list (lambda (protocol . rest) (apply list-sessions host protocol rest)))
        (cons 'delete (lambda (protocol external) (delete-session host protocol external)))
        (cons 'select-model (lambda (session-id provider model . reasoning)
                              (apply select-model host session-id provider model reasoning)))
        (cons 'fork (lambda (protocol external at) (fork host protocol external at)))
        (cons 'rewind (lambda (protocol external at text) (rewind host protocol external at text)))
        (cons 'history (lambda (session-id cursor limit order)
                         (history host session-id cursor limit order)))
        (cons 'trajectory (lambda (session-id cursor limit order)
                            (trajectory host session-id cursor limit order)))
        (cons 'models (lambda () (models host)))
        (cons 'skills-catalogue (lambda () (skills-catalogue host)))
        (cons 'mcp-servers (lambda () (mcp-servers host)))
        (cons 'schedule-list (lambda () (schedule-list host)))
        ;; protocol.md §Approval: the preset in force, or nothing when the deployment named
        ;; none — an absence, not an error.
        (cons 'approval-preset (lambda () (approval-preset host)))
        ;; protocol.md §Projects: the roster, the creation, and the move. A project is an
        ;; entity of its own; a session belongs to one by a relation.
        (cons 'project-list (lambda () (project-list host)))
        (cons 'project-create (lambda (name description) (project-create host name description)))
        (cons 'project-move (lambda (protocol external project)
                              (project-move host protocol external project)))
        ;; protocol.md §Context pressure: the reading, or nothing when the backend has none.
        (cons 'pressure (lambda (session-id) (pressure host session-id)))
        (cons 'usage (lambda (session-id) (usage host session-id)))
        (cons 'queue (lambda (session-id) (queue host session-id)))
        (cons 'jobs (lambda (session-id) (jobs-reading host session-id)))
        (cons 'config-describe (lambda () (config-describe host)))
        (cons 'config-set (lambda (component field value) (config-set host component field value)))
        (cons 'host host)))

(define (protocol-host-effect-body ctx config)
  "The effect body: a host over the sessions source the program provides on the context.

   The backend reads the source late — when a session is asked for — because the effect
   body runs before the program wires the harness.

   The mapping is a STORE with a path under the deployment's home, when the program puts
   one there: \"a restart restores it without an upstream format\" (protocol-host.md)."
  (let* ((store (new-store (list (cons 'path
                                       (lambda ()
                                         (let ((home (ctx-ref/unchecked ctx 'eutopia-home #f)))
                                           (and home (string-append home "/mapping.scm"))))))))
         (host (make-protocol-host #:backend (make-session-backend-from-source ctx)
                                   #:store store)))
    (ctx-provide ctx 'eutopia-protocol-host (protocol-host-service host))
    host))
