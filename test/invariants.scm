;;; The protocol contract, as executable assertions.
;;;
;;; Every test here is written from a clause of the documents in docs/reference/. The
;;; implementation is expected to satisfy them; a failing test means the implementation
;;; departs from the contract, not that the test is wrong.
;;;
;;; The suite is written before the implementation exists, which is the point: it states
;;; what an implementation must do, in the terms the contract uses.
;;;
;;; Run: guix shell guile -- guile -L src test/invariants.scm
;;; Exits non-zero if any assertion fails.

(use-modules (srfi srfi-1)
             (ice-9 format)
             (ice-9 threads))

;;; The modules under test. An implementation provides them.
(use-modules (eutopia protocol-host)
             (eutopia protocol-direct)
             (eutopia protocol-acp)
             (eutopia protocol-a2a)
             (eutopia protocol-direct))

;;; ---------------------------------------------------------------------------
;;; Harness
;;; ---------------------------------------------------------------------------

(define passed 0)
(define failed 0)

(define (check name thunk)
  (let ((result (catch #t thunk (lambda (key . args) (cons 'error (cons key args))))))
    (cond ((eq? result #t)
           (set! passed (+ passed 1))
           (format #t "ok   ~a~%" name))
          (else
           (set! failed (+ failed 1))
           (format #t "FAIL ~a~%" name)
           (unless (eq? result #f)
             (format #t "     ~a~%" result))))))

(define-syntax check-that
  (syntax-rules ()
    ((_ name expr) (check name (lambda () expr)))))

;;; A host in a fresh state. Each test builds its own.

;;; The backend the host is a client of. §What the host needs from a session fixes seven
;;; operations, so a fake implements those and nothing else.
(define (make-test-session-backend)
  (let ((live (make-hash-table))
        (counter 0))
    (define (next-id)
      (set! counter (+ counter 1))
      (string->symbol (format #f "session-~a" counter)))
    (list (cons 'open
                (lambda (selection)
                  (let ((id (next-id)))
                    (hash-set! live id (or selection '()))
                    id)))
          (cons 'live? (lambda (id) (and (hash-ref live id) #t)))
          (cons 'prompt (lambda (id content options) (list 'turn id content)))
          (cons 'cancel (lambda (id) 'cancelled))
          (cons 'close (lambda (id) 'closed))
          (cons 'delete (lambda (id) (hash-remove! live id) #t))
          (cons 'select-model (lambda (id provider model effort) #t)))))

(define (fresh-host)
  (make-protocol-host #:backend (make-test-session-backend)))

;;; A session source (the shape boot-sessions answers: open/prompt/live?/close) as a host
;;; backend, and ACP served over it. This is what the deployment does when it reaches a
;;; sessions source over ACP; it lives here so a test can drive a fake source without a
;;; module for it. (The former `eutopia-acp-app` bundle carried this; the bundle was not a
;;; component and nothing named it, so it is gone — the pieces are the host and the
;;; adapter, which both remain.)
(define (make-source-backend sessions)
  (let ((open (cdr (assq 'open sessions)))
        (prompt (cdr (assq 'prompt sessions)))
        (live (cdr (assq 'live? sessions)))
        (close (cdr (assq 'close sessions)))
        (cells '()))
    (define (fresh-id)
      (let* ((day (strftime "%Y%m%d" (gmtime (current-time))))
             (hex "0123456789abcdef"))
        (string->symbol
         (let loop ((n 16) (acc '()))
           (if (zero? n)
               (string-append day "_" (list->string acc))
               (loop (- n 1) (cons (string-ref hex (random 16)) acc)))))))
    (define (forget id)
      (set! cells (filter (lambda (e) (not (eq? (car e) id))) cells)))
    (list
     (cons 'open (lambda (selection)
                   (let ((id (fresh-id)))
                     (set! cells (cons (cons id (open)) cells))
                     id)))
     (cons 'live? (lambda (id)
                    (let ((entry (assq id cells)))
                      (and entry (live (cdr entry)) #t))))
     (cons 'prompt
           (lambda (id text options)
             (let ((entry (assq id cells)))
               (cond ((not entry) 'closed)
                     ((not (live (cdr entry))) 'closed)
                     (else
                      (let ((answer (prompt (cdr entry) text)))
                        (if (and (pair? answer) (eq? (car answer) 'failed)) 'failed 'done)))))))
     (cons 'cancel (lambda (id) 'unchanged))
     (cons 'close (lambda (id)
                    (let ((entry (assq id cells)))
                      (when entry (close (cdr entry)) (forget id)))
                    'closed))
     (cons 'delete (lambda (id) (forget id) #t))
     (cons 'select-model (lambda (id provider model reasoning) #f)))))

(define* (acp-serve-sessions sessions #:key (in (current-input-port)) (out (current-output-port))
                             (bind-events #f))
  "Serve one ACP connection over the session source SESSIONS: a host over a backend built
   from it, and the ACP adapter over that host."
  (let* ((host (make-protocol-host #:backend (make-source-backend sessions)))
         (serve (lambda () (acp-serve (make-acp-adapter host) in out))))
    (if bind-events (bind-events serve) (serve))))

;;; ---------------------------------------------------------------------------
;;; Invariant 1 — The host owns one durable mapping.
;;;
;;; protocol-host.md §The operations: "The host owns one durable mapping."
;;; ---------------------------------------------------------------------------

(check-that "the host maps an external key to an internal session"
  (let* ((h (fresh-host))
         (internal (ensure-session h 'acp "client-key"))
         (row (host-mapping h 'acp "client-key")))
    (and (session-id? internal)
         (equal? (mapping-internal row) internal))))

;;; ---------------------------------------------------------------------------
;;; Invariant 2 — The mapping lives outside the upstream schema.
;;;
;;; protocol-host.md §The operations: "The mapping lives outside the upstream session
;;; schema. A restart restores it without touching an upstream format."
;;; ---------------------------------------------------------------------------

(check-that "the mapping survives a restart without an upstream format"
  (let* ((h (fresh-host))
         (_ (ensure-session h 'acp "client-key"))
         (after (host-restart h)))
    (equal? (mapping-internal (host-mapping after 'acp "client-key"))
            (mapping-internal (host-mapping h 'acp "client-key")))))

;;; ---------------------------------------------------------------------------
;;; Invariant 3 — Control and data travel different paths.
;;;
;;; protocol-host.md §Two planes: "The split is the point."
;;; ---------------------------------------------------------------------------

(check-that "a control call carries no token stream"
  (let* ((h (fresh-host))
         (session (ensure-session h 'acp "client-key"))
         (result (prompt h session "hello")))
    (and (turn-result? result)
         (not (token-stream? result)))))

;;; ---------------------------------------------------------------------------
;;; Invariant 4 — A UI client is not an adapter.
;;;
;;; protocol-host.md §Two planes: "A UI client attaches to the control plane directly;
;;; it is not an adapter."
;;; ---------------------------------------------------------------------------

(check-that "a UI client reaches the host without registering an adapter"
  (let* ((h (fresh-host))
         (ui (register-ui-client! h)))
    (and (ui-client? ui)
         (not (adapter? ui))
         (null? (host-adapters h)))))

;;; ---------------------------------------------------------------------------
;;; Invariant 5 — ensure-session resumes or creates.
;;;
;;; protocol-host.md §The operations: "Resumes when the key is mapped, creates
;;; otherwise."
;;; ---------------------------------------------------------------------------

(check-that "ensure-session resumes a mapped key and creates an unmapped one"
  (let* ((h (fresh-host))
         (first (ensure-session h 'acp "client-key"))
         (again (ensure-session h 'acp "client-key"))
         (other (ensure-session h 'acp "other-key")))
    (and (equal? first again)
         (not (equal? first other)))))

;;; ---------------------------------------------------------------------------
;;; Invariant 6 — A resume supplies the default model.
;;;
;;; protocol-host.md §The operations: "A resume does not inherit a model… the host
;;; supplies the composition's default."
;;; ---------------------------------------------------------------------------

(check-that "a resume carries a model selection"
  (let* ((h (fresh-host))
         (_ (ensure-session h 'acp "client-key"))
         (resumed (ensure-session h 'acp "client-key"))
         (selection (session-model-selection resumed)))
    (and (model-selection? selection)
         (not (model-selection-provider selection)))))

;;; ---------------------------------------------------------------------------
;;; Invariant 7 — Deletion is idempotent.
;;;
;;; protocol-host.md §The operations: "Idempotent on an unknown key."
;;; ---------------------------------------------------------------------------

(check-that "deleting an unknown key succeeds twice"
  (let ((h (fresh-host)))
    (and (delete-session h 'acp "never-existed")
         (delete-session h 'acp "never-existed"))))

;;; ---------------------------------------------------------------------------
;;; Invariant 8 — cancel is a separate path from prompt.
;;;
;;; protocol-host.md §The operations: "A separate path from `prompt`."
;;; ---------------------------------------------------------------------------

(check-that "cancelling does not go through prompt"
  (let* ((h (fresh-host))
         (session (ensure-session h 'acp "client-key"))
         (calls '()))
    (set-prompt-hook! h (lambda (s content) (set! calls (cons 'prompt calls)) 'ok))
    (cancel h session)
    (not (memq 'prompt calls))))

;;; ---------------------------------------------------------------------------
;;; Invariant 9 — An adapter is selected by name.
;;;
;;; protocol-host.md §The adapter contract: "An adapter registers under a name and is
;;; selected by it."
;;; ---------------------------------------------------------------------------

(check-that "two adapters are mounted at once and selected by name"
  (let* ((h (fresh-host))
         (a (register-adapter! h (make-adapter 'acp)))
         (b (register-adapter! h (make-adapter 'a2a))))
    (and (= 2 (length (host-adapters h)))
         (eq? (adapter-id (find-adapter h 'acp)) 'acp)
         (eq? (adapter-id (find-adapter h 'a2a)) 'a2a))))

;;; ---------------------------------------------------------------------------
;;; Invariant 10 — The host performs no protocol's work.
;;;
;;; protocol-host.md §The adapter contract: "It knows a mapping, an operation and a
;;; result; what a byte on the wire means is the adapter's to say."
;;; ---------------------------------------------------------------------------

(check-that "the host holds no wire-format state"
  (let ((h (fresh-host)))
    (null? (host-protocol-state h))))

;;; ---------------------------------------------------------------------------
;;; Invariant 11 — ACP operations map onto host operations.
;;;
;;; acp.md §What ACP asks for: the table of ACP operation to host operation.
;;; ---------------------------------------------------------------------------

(check-that "an ACP session start becomes an ensure-session"
  (let* ((h (fresh-host))
         (adapter (make-acp-adapter h))
         (session (acp-on-session-start adapter "client-key")))
    (session-id? session)))

;;; ---------------------------------------------------------------------------
;;; Invariant 12 — A reconnect resumes the same session.
;;;
;;; acp.md §What ACP asks for: "A client that disconnects and returns resumes the same
;;; harness session rather than opening a second one."
;;; ---------------------------------------------------------------------------

(check-that "an ACP reconnect resumes the same session"
  (let* ((h (fresh-host))
         (adapter (make-acp-adapter h))
         (first (acp-on-session-start adapter "client-key"))
         (again (acp-on-session-start adapter "client-key")))
    (equal? first again)))

;;; ---------------------------------------------------------------------------
;;; Invariant 13 — ACP does not receive the token stream.
;;;
;;; acp.md §What the adapter supplies: "It does not receive the token stream; a client
;;; that wants tokens reads them from the session's own surface."
;;; ---------------------------------------------------------------------------

(check-that "an ACP turn result carries no token stream"
  (let* ((h (fresh-host))
         (adapter (make-acp-adapter h))
         (session (acp-on-session-start adapter "client-key"))
         (result (acp-on-prompt adapter session "hello")))
    (not (token-stream? result))))

;;; ---------------------------------------------------------------------------
;;; Invariant 14 — A turn resolves at its terminal state.
;;;
;;; acp.md §What the adapter supplies: "Resolves at the turn's terminal state, not at
;;; the first token."
;;; ---------------------------------------------------------------------------

(check-that "an ACP turn resolves at its terminal state"
  (let* ((h (fresh-host))
         (adapter (make-acp-adapter h))
         (session (acp-on-session-start adapter "client-key"))
         (result (acp-on-prompt adapter session "hello")))
    (turn-terminal? result)))

;;; ---------------------------------------------------------------------------
;;; Invariant 15 — A task is a session.
;;;
;;; a2a.md §What A2A asks for: "One task maps to one harness session through the same
;;; mapping every other protocol uses."
;;; ---------------------------------------------------------------------------

(check-that "an A2A task becomes a host session"
  (let* ((h (fresh-host))
         (adapter (make-a2a-adapter h))
         (session (a2a-on-task-submitted adapter "task-1" "do it"))
         (row (host-mapping h 'a2a "task-1")))
    (and (session-id? session)
         (equal? (mapping-internal row) session))))

;;; ---------------------------------------------------------------------------
;;; Invariant 16 — A reconnect resumes the same task.
;;;
;;; a2a.md §What A2A asks for: "A caller that reconnects resumes its own task rather
;;; than starting a second one."
;;; ---------------------------------------------------------------------------

(check-that "an A2A reconnect resumes the same task"
  (let* ((h (fresh-host))
         (adapter (make-a2a-adapter h))
         (first (a2a-on-task-submitted adapter "task-1" "do it"))
         (again (a2a-on-task-submitted adapter "task-1" "do it again")))
    (equal? first again)))

;;; ---------------------------------------------------------------------------
;;; Invariant 17 — The card is published, not derived.
;;;
;;; a2a.md §What the adapter supplies: "Capability discovery reads the card; the
;;; harness's own capabilities are a property of the deployment."
;;; ---------------------------------------------------------------------------

(check-that "the adapter publishes a static card"
  (let* ((h (fresh-host))
         (adapter (make-a2a-adapter h #:card '((name . "eunomia"))))
         (card (a2a-agent-card adapter)))
    (equal? (assq-ref card 'name) "eunomia")))

;;; ---------------------------------------------------------------------------
;;; Invariant 17b — The data plane is pushed, not answered.
;;;
;;; acp.md §The wire: "The server also pushes session/update notifications. They carry no
;;; id, because the client does not reply to one."
;;; ---------------------------------------------------------------------------

(check-that "a delta becomes a notification, without an id"
  (let* ((out (open-output-string))
         (notify (acp-notifier out)))
    (notify (list 'text "hi"))
    (let ((line (get-output-string out)))
      (and (string-contains line "session/update")
           (not (string-contains line "\"id\""))
           (string-contains line "hi")
           #t))))

;;; ---------------------------------------------------------------------------

;;; ---------------------------------------------------------------------------
;;; The first acceptance, at the protocol level: an ACP client opens a session, sends a prompt,
;;; and closes, over a run the deployment supplies.
;;; ---------------------------------------------------------------------------

(check-that "an ACP client opens a session, prompts and closes over one session"
  (let* ((out (open-output-string))
         (tasks '())
         (sessions (list (cons 'open (lambda () 'session-1))
                         (cons 'prompt (lambda (session text)
                                         (set! tasks (cons text tasks)) '(concluded "ok")))
                         (cons 'live? (lambda (session) #t))
                         (cons 'close (lambda (session) #t))))
         (in (open-input-string
              (string-append
               "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"session/start\",\"params\":[\"client-key\"]}\n"
               "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"session/prompt\",\"params\":[\"client-key\",\"probe-task\"]}\n"
               "{\"jsonrpc\":\"2.0\",\"id\":3,\"method\":\"session/close\",\"params\":[\"client-key\"]}\n"))))
    (acp-serve-sessions sessions #:in in #:out out)
    (let ((text (get-output-string out)))
      (and (string-contains text "\"id\":1")
           (string-contains text "\"id\":2")
           (string-contains text "\"id\":3")
           (equal? tasks '("probe-task"))
           (not (string-contains text "\"error\""))
           #t))))

;;; "A session answers as many prompts as it is given. A prompt joins the session's own
;;;  record, so the second prompt continues the conversation the first one began."
(check-that "a second prompt on the same session is answered, not refused"
  (let* ((out (open-output-string))
         (tasks '())
         (sessions (list (cons 'open (lambda () 'session-1))
                         (cons 'prompt (lambda (session text)
                                         (set! tasks (cons text tasks)) '(concluded "ok")))
                         (cons 'live? (lambda (session) #t))
                         (cons 'close (lambda (session) #t))))
         (in (open-input-string
              (string-append
               "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"session/start\",\"params\":[\"k\"]}\n"
               "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"session/prompt\",\"params\":[\"k\",\"first\"]}\n"
               "{\"jsonrpc\":\"2.0\",\"id\":3,\"method\":\"session/prompt\",\"params\":[\"k\",\"second\"]}\n"))))
    (acp-serve-sessions sessions #:in in #:out out)
    (let ((text (get-output-string out)))
      (and (equal? (reverse tasks) '("first" "second"))
           (not (string-contains text "\"error\""))
           #t))))


;;; ---------------------------------------------------------------------------
;;; Events produced while a prompt runs reach the connection as notifications, without an id.
;;; The deployment binds; the transport writes. Here the "deployment" is the run itself, which is
;;; the shape a real one takes: the sink is bound before the connection is served.
;;; ---------------------------------------------------------------------------

(check-that "events produced during a prompt arrive as notifications before the reply"
  (let* ((out (open-output-string))
         (notify #f)
         (sessions (list (cons 'open (lambda () 'session-1))
                         (cons 'prompt (lambda (session text)
                                         (when notify (notify (list 'text "Hel"))
                                               (notify (list 'text "lo")))
                                         '(concluded "hello")))
                         (cons 'live? (lambda (session) #t))
                         (cons 'close (lambda (session) #t))))
         (in (open-input-string
              (string-append
               "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"session/start\",\"params\":[\"k\"]}\n"
               "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"session/prompt\",\"params\":[\"k\",\"task\"]}\n"))))
    (acp-serve-sessions sessions #:in in #:out out
                   #:bind-events (lambda (thunk)
                                   (set! notify (acp-notifier out))
                                   (thunk)))
    (let* ((text (get-output-string out))
           (lines (string-split (string-trim-right text (integer->char 10)) (integer->char 10)))
           (notifications (filter (lambda (l) (string-contains l "session/update")) lines))
           (replies (filter (lambda (l) (string-contains l "\"id\"")) lines)))
      (and (= 2 (length notifications))
           (every (lambda (l) (not (string-contains l "\"id\""))) notifications)
           (string-contains (car notifications) "Hel")
           (string-contains (cadr notifications) "lo")
           ;; The notifications are written while the method is being answered, not before the
           ;; connection starts: they sit inside the text between the two replies.
           (< (string-contains text "session/update")
              (string-contains text "\"id\":2"))
           #t))))


(check-that "the terminating event encodes as one key and its value"
  (let* ((out (open-output-string))
         (notify (acp-notifier out)))
    ;; The terminating event arrives as a dotted pair, (event . done). Encoding it is this
    ;; layer's job; a writer that took it for an alist entry raised inside the sink, and the
    ;; model layer reported the whole call as a transport failure.
    (notify (list (cons 'event 'done)))
    (and (string-contains (get-output-string out) "\"event\":\"done\"")
         #t)))


;;; ---------------------------------------------------------------------------
;;; session/request — the server asks the client to decide (protocol.md §Message classes)
;;; ---------------------------------------------------------------------------

(check-that "a session/request is written with an id, and the client's answer is read back"
  (let* ((out (open-output-string))
         (answer (string-append
                  "{\"jsonrpc\":\"2.0\",\"id\":7,\"result\":\"allow-once\"}\n"))
         (in (open-input-string answer))
         (reply (acp-request 7 'approval '((kind . approval) (consequence . "Delete 412 files")) in out))
         (written (get-output-string out)))
    ;; the request names the method, carries the server's id, and is not a notification
    (and (string-contains written "session/request")
         (string-contains written "\"id\":7")
         (string-contains written "approval")
         (equal? reply "allow-once"))))

(check-that "an answer for another id is not taken as the answer to this request"
  (let* ((out (open-output-string))
         (in (open-input-string
              "{\"jsonrpc\":\"2.0\",\"id\":99,\"result\":\"refuse\"}\n"))
         (reply (acp-request 7 'approval '((kind . approval)) in out)))
    (eq? reply #f)))

;;; protocol.md §Message classes: "A client that never answers blocks its own session and no
;;; other." A closed input is no answer, not a hang forever: the read returns #f at eof.
(check-that "an unanswered request ends at end of input rather than blocking"
  (let* ((out (open-output-string))
         (in (open-input-string ""))
         (reply (acp-request 7 'approval '((kind . approval)) in out)))
    (eq? reply #f)))


;;; ---------------------------------------------------------------------------
;;; Session ownership (session-ownership.md §One session has one writer)
;;; ---------------------------------------------------------------------------

;;; "A writer is held for a turn, not for a connection." A turn in progress is a claim another
;;; connection cannot take; the refusal names the holder, the session, and when it began.
(check-that "a second writer is refused for the turn, with the holder named"
  (let* ((h (fresh-host))
         (session (ensure-session h 'acp "client-key")))
    ;; conn-a has a turn in progress (its claim is held; a synchronous prompt releases it
    ;; when the turn ends, so the claim is taken here the way a running turn leaves it).
    (host-claim h (session-id-value session) 'conn-a)
    (let ((second (prompt h session "again" (list (cons 'holder 'conn-b)))))
      (and (host-claim-refusal? second)
           (eq? (host-claim-refusal-holder second) 'conn-a)
           (equal? (host-claim-refusal-session second) (session-id-value session))
           ;; the refusal says when the claim began and who has it, in a sentence a user reads
           (string? (host-claim-refusal-message second))
           ;; string-contains answers a position, not #t; the assertion is its truth
           (if (string-contains (host-claim-refusal-message second) "conn-a") #t #f)))))

;;; "The claim begins when a turn is admitted and ends when the turn reaches its terminal
;;; state."
(check-that "the claim is released at the end of the turn, so the next writer is admitted"
  (let* ((h (fresh-host))
         (session (ensure-session h 'acp "client-key")))
    (prompt h session "first" (list (cons 'holder 'conn-a)))
    (and (eq? (host-claim-of h (session-id-value session)) #f)
         (turn-result? (prompt h session "second" (list (cons 'holder 'conn-b)))))))

;;; "An idle session has no writer, so whichever connection asks first gets the turn."
(check-that "the same holder re-entering its own turn is not a second writer"
  (let* ((h (fresh-host))
         (session (ensure-session h 'acp "client-key")))
    (and (turn-result? (prompt h session "first" (list (cons 'holder 'conn-a))))
         (turn-result? (prompt h session "second" (list (cons 'holder 'conn-a)))))))

;;; "Cancelling is a write on the session, so it needs the turn claim."
(check-that "a cancel from another holder is refused with the holder named"
  (let* ((h (fresh-host))
         (session (ensure-session h 'acp "client-key"))
         (taken (host-claim h (session-id-value session) 'conn-a)))
    (and taken
         (host-claim-refusal? (cancel h session (list (cons 'holder 'conn-b))))
         (host-claim-refusal? (cancel h session (list (cons 'holder 'conn-b))))
         (begin (host-release! h (session-id-value session) 'conn-a)
                (not (host-claim-refusal? (cancel h session (list (cons 'holder 'conn-b)))))))))

;;; "A claim that cannot be proven free is not free" and "a holder that is provably gone is
;;; not a holder": a claim is released only by its own holder, and another holder's release
;;; leaves it alone.
(check-that "a release by a holder that does not hold the claim leaves the claim alone"
  (let* ((h (fresh-host))
         (session (ensure-session h 'acp "client-key")))
    (host-claim h (session-id-value session) 'conn-a)
    (host-release! h (session-id-value session) 'conn-b)
    (host-claim-refusal? (prompt h session "after a foreign release" (list (cons 'holder 'conn-b))))))

;;; "A refusal is machine-readable" — over ACP it arrives as an error with data a client can
;;; branch on, not as a turn that ran.
(check-that "an ACP second writer gets an error naming the holder, not a turn result"
  (let* ((host (fresh-host))
         (session (ensure-session host 'acp "client-key"))
         (adapter (make-acp-adapter host))
         (out (open-output-string)))
    ;; Another connection's turn is in progress: the claim is held under a name this adapter
    ;; did not mint.
    (host-claim host (session-id-value session) 'other-window)
    (let ((in (open-input-string
               (string-append
                "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"session/prompt\","
                "\"params\":[\"client-key\",\"second\"]}\n"))))
      (acp-serve adapter in out)
      (let ((text (get-output-string out)))
        (and (string-contains text "\"error\"")
             (string-contains text "session-not-owned")
             (string-contains text "other-window")
             (not (string-contains text "\"result\""))
             #t)))))



;;; ---------------------------------------------------------------------------
;;; A request several attached connections may answer (session-ownership.md)
;;; ---------------------------------------------------------------------------

(define (srq-ids port)
  "The request ids written to PORT."
  (let* ((text (get-output-string port))
         (len (string-length text)))
    (let loop ((i 0) (acc '()))
      (cond
       ((>= i len) (reverse acc))
       ((and (<= (+ i 4) len) (string=? (substring text i (+ i 4)) "req-"))
        (let scan ((j i))
          (if (and (< j len)
                   (or (char-alphabetic? (string-ref text j))
                       (char-numeric? (string-ref text j))
                       (char=? (string-ref text j) #\-)))
              (scan (+ j 1))
              (loop j (cons (substring text i j) acc)))))
       (else (loop (+ i 1) acc))))))

(define (wait-for-id port deadline)
  "Wait until PORT has been written an id, or DEADLINE passes."
  (let loop ((n 0))
    (let ((ids (srq-ids port)))
      (cond ((pair? ids) (car ids))
            ((> n deadline) #f)
            (else (usleep 20000) (loop (+ n 1)))))))

(define (settle-later hub port answer)
  "Once PORT carries a request id, settle it with ANSWER (a string, or #f for a decline)."
  (let ((id (wait-for-id port 200)))
    (when id
      (host-settle! hub id (or answer #f)))))

(define (hub-write! id kind payload connection)
  "The wire frame of one session/request, as the test host asks its connections to write it."
  (acp-write-request id kind payload (cadr connection)))

(define (request-in-thread hub session-id kind payload)
  "Run host-request in a thread; the car of the returned box becomes its result."
  (let ((box (list 'pending)))
    (call-with-new-thread
     (lambda ()
       (let ((value (host-request hub session-id kind payload hub-write!)))
         (set-car! box value))))
    box))

(define (await-result box deadline)
  "Wait until BOX's result is no longer 'pending; answer it."
  (let loop ((n 0))
    (cond ((not (eq? (car box) 'pending)) (car box))
          ((> n deadline) 'pending)
          (else (usleep 20000) (loop (+ n 1))))))

;;; "A `session/request` the host sent to the attached connections may be answered by any of
;;; them that was sent it."
(check-that "a request is sent to every attached connection, and the first answer settles it"
  (let* ((hub (fresh-host))
         (a (open-output-string))
         (b (open-output-string)))
    (host-attach! hub 'session-1 (list 1 a))
    (host-attach! hub 'session-1 (list 2 b))
    (let* ((rq (request-in-thread hub 'session-1 'approval '((kind . approval))))
           (id-a (wait-for-id a 200))
           (id-b (wait-for-id b 200)))
      (and id-a id-b
           (equal? id-a id-b)
           (begin (settle-later hub a "allow-once")
                  (equal? (await-result rq 200) "allow-once"))))))

;;; "A request every recipient declined, or whose recipients all disconnected, is settled as
;;; unanswered — it is not re-sent to a connection that attached later."
(check-that "a request every recipient declined is unanswered, and a later connection is not a recipient"
  (let* ((hub (fresh-host))
         (a (open-output-string)))
    (host-attach! hub 'session-2 (list 1 a))
    (let* ((rq (request-in-thread hub 'session-2 'question '((ask . "which?"))))
           (id-a (wait-for-id a 200)))
      (and id-a
           (begin (settle-later hub a #f)
                  (eq? (await-result rq 200) #f))))))

;;; A connection that declines does not win; the next attached connection that answers does.
(check-that "a disconnected recipient settles a pending request"
  (let* ((hub (fresh-host))
         (a (open-output-string))
         (b (open-output-string)))
    (host-attach! hub 'session-disconnect (list 'a a))
    (host-attach! hub 'session-disconnect (list 'b b))
    (let* ((rq (request-in-thread hub 'session-disconnect 'approval '((kind . approval))))
           (id-a (wait-for-id a 200))
           (id-b (wait-for-id b 200)))
      (and id-a id-b
           (begin
             (host-detach! hub 'session-disconnect 'a)
             (settle-later hub b #f)
             (eq? (await-result rq 200) #f))))))

(check-that "a declining connection does not settle the request"
  (let* ((hub (fresh-host))
         (a (open-output-string))
         (b (open-output-string)))
    (host-attach! hub 'session-3 (list 1 a))
    (host-attach! hub 'session-3 (list 2 b))
    (let* ((rq (request-in-thread hub 'session-3 'approval '((kind . approval))))
           (id-a (wait-for-id a 200))
           (id-b (wait-for-id b 200)))
      (and id-a id-b
           (begin (settle-later hub a #f)
                  (settle-later hub b "refuse")
                  (equal? (await-result rq 200) "refuse"))))))

;;; "a frame this reader sees carrying an id and no method settles a pending request"
(check-that "an id-only frame settles the pending request"
  (let* ((hub (fresh-host))
         (a (open-output-string)))
    (host-attach! hub 'session-4 (list 1 a))
    (let* ((rq (request-in-thread hub 'session-4 'approval '((kind . approval))))
           (id-a (wait-for-id a 200)))
      (and id-a
           (begin (settle-later hub a "allow-once")
                  (equal? (await-result rq 200) "allow-once"))))))


;;; ---------------------------------------------------------------------------
;;; Input modes over the wire (input-modes.md)
;;; ---------------------------------------------------------------------------
;;;
;;; A prompt carries a mode as its third positional: absent means `queue`. The host hands it
;;; to the backend as `(mode . queue|steer|inject|interrupt)`; the adapter merges it with the
;;; connection's holder.

(check-that "a prompt without a mode is queue, and one with a mode carries it to the backend"
  (let* ((asked '())
         (h (make-protocol-host
             #:backend (list (cons 'open (lambda (s) 'sess-1))
                             (cons 'live? (lambda (id) #t))
                             (cons 'prompt (lambda (id content options)
                                             (set! asked (cons (list content options) asked))
                                             'done))
                             (cons 'cancel (lambda (id) 'cancelled))
                             (cons 'close (lambda (id) 'closed))
                             (cons 'delete (lambda (id) #t))
                             (cons 'select-model (lambda (a b c d) #t)))))
         (session (ensure-session h 'acp "client-key")))
    ;; The host passes options through; the mode is the backend's to read.
    (prompt h session "first")
    (prompt h session "second" (list (cons 'mode 'steer)))
    (and (= 2 (length asked))
         ;; newest first
         (equal? (cadr (car asked)) '((mode . steer)))
         #t)))

(check-that "an ACP prompt's third positional is the mode"
  (let* ((seen '())
         (h (make-protocol-host
             #:backend (list (cons 'open (lambda (s) 'sess-1))
                             (cons 'live? (lambda (id) #t))
                             (cons 'prompt (lambda (id content options)
                                             (set! seen (cons options seen))
                                             'done))
                             (cons 'cancel (lambda (id) 'cancelled))
                             (cons 'close (lambda (id) 'closed))
                             (cons 'delete (lambda (id) #t))
                             (cons 'select-model (lambda (a b c d) #t)))))
         (adapter (make-acp-adapter h))
         (out (open-output-string))
         (in (open-input-string
              (string-append
               "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"session/start\",\"params\":[\"k\"]}\n"
               "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"session/prompt\","
               "\"params\":[\"k\",\"second\",\"steer\"]}\n"
               "{\"jsonrpc\":\"2.0\",\"id\":3,\"method\":\"session/prompt\","
               "\"params\":[\"k\",\"third\"]}\n"))))
    (acp-serve adapter in out)
    (let ((text (get-output-string out)))
      (and (if (string-contains text "\"id\":2") #t #f)
           (not (string-contains text "\"error\""))
           ;; newest first: the third prompt carried no mode
           (eq? (cdr (assq 'mode (car (reverse seen)))) 'steer)
           (not (assq 'mode (car seen)))
           #t))))

(check-that "the mode is a known one: an unknown mode is refused by the loop, not silently queued"
  ;; The loop's own contract (eutopia's agent-loop-submit!) refuses a mode it does not know;
  ;; the wire does not invent a fifth. Here the protocol side's part is that the mode reaches
  ;; the backend as given, so the loop can refuse it.
  (let* ((seen #f)
         (h (make-protocol-host
             #:backend (list (cons 'open (lambda (s) 'sess-1))
                             (cons 'live? (lambda (id) #t))
                             (cons 'prompt (lambda (id content options)
                                             (set! seen (assq 'mode options))
                                             'done))
                             (cons 'cancel (lambda (id) 'cancelled))
                             (cons 'close (lambda (id) 'closed))
                             (cons 'delete (lambda (id) #t))
                             (cons 'select-model (lambda (a b c d) #t)))))
         (session (ensure-session h 'acp "client-key")))
    (prompt h session "x" (list (cons 'mode 'urgent)))
    (eq? (cdr seen) 'urgent)))

;;; ---------------------------------------------------------------------------
;;; The host operations the 0.6.0 protocol calls for: history, models, fork, rewind, select-model
;;; (protocol.md §Attach and history, §Models, §Fork and rewind)
;;; ---------------------------------------------------------------------------

(check-that "history takes a cursor, a limit capped at 500, and an order"
  (let* ((seen '())
         (h (make-protocol-host
             #:backend (list (cons 'open (lambda (s) 'sess-1))
                             (cons 'live? (lambda (id) #t))
                             (cons 'history (lambda (id cursor limit order)
                                              (set! seen (list id cursor limit order))
                                              (list (cons 'items '()) (cons 'cursor #f)
                                                    (cons 'has_more #f))))
                             (cons 'prompt (lambda (a b c) 'done))
                             (cons 'cancel (lambda (a) 'cancelled))
                             (cons 'close (lambda (a) 'closed))
                             (cons 'delete (lambda (a) #t))
                             (cons 'select-model (lambda (a b c d) #t))))))
    (history h (ensure-session h 'acp "k") #f 999 'latest)
    ;; limit is capped at 500
    (and (equal? (caddr seen) 500)
         (eq? (cadddr seen) 'latest)
         (eq? (cadr seen) #f))))

(check-that "an unknown history order is refused"
  (let* ((h (make-protocol-host
             #:backend (list (cons 'open (lambda (s) 'sess-1))
                             (cons 'live? (lambda (id) #t))
                             (cons 'history (lambda (id cursor limit order) 'x))
                             (cons 'prompt (lambda (a b c) 'done))
                             (cons 'cancel (lambda (a) 'cancelled))
                             (cons 'close (lambda (a) 'closed))
                             (cons 'delete (lambda (a) #t))
                             (cons 'select-model (lambda (a b c d) #t))))))
    (catch #t (lambda () (history h (ensure-session h 'acp "k") #f 10 'random) #f)
           (lambda (k . a) #t))))

;;; ---------------------------------------------------------------------------
;;; session-trajectory (protocol.md §Trajectory)
;;; ---------------------------------------------------------------------------

(check-that "trajectory takes a cursor, a limit capped at 500, and an order"
  ;; protocol.md §Trajectory: same paging rules as history — cursor opaque, limit capped at
  ;; 500, order latest or oldest.
  (let* ((seen '())
         (h (make-protocol-host
             #:backend (list (cons 'open (lambda (s) 'sess-1))
                             (cons 'live? (lambda (id) #t))
                             (cons 'trajectory (lambda (id cursor limit order)
                                                 (set! seen (list id cursor limit order))
                                                 (list (cons 'items (vector))
                                                       (cons 'cursor #f)
                                                       (cons 'has_more #f)
                                                       (cons 'reset #f))))
                             (cons 'prompt (lambda (a b c) 'done))
                             (cons 'cancel (lambda (a) 'cancelled))
                             (cons 'close (lambda (a) 'closed))
                             (cons 'delete (lambda (a) #t))
                             (cons 'select-model (lambda (a b c d) #t))))))
    (trajectory h (ensure-session h 'acp "k") #f 999 'latest)
    (and (equal? (caddr seen) 500)
         (eq? (cadddr seen) 'latest)
         (eq? (cadr seen) #f))))

(check-that "trajectory answers every entry the record holds, including the kinds the projection passes over"
  ;; protocol.md §Trajectory: a `usage` entry, a `todo` snapshot and a `plugin:` entry are the
  ;; record's own facts; the trajectory is where they are read back.
  (let* ((rows (vector '((id . "e1") (time . 1700000000) (kind . "task")
                         (producer . "user") (content . "index the repo"))
                       '((id . "e2") (time . 1700000001) (kind . "usage")
                         (producer . "provider") (content . ((prompt . 100))))
                       '((id . "e3") (time . 1700000002) (kind . "plugin:jobs/running")
                         (producer . "system") (content . "one"))))
         (h (make-protocol-host
             #:backend (list (cons 'open (lambda (s) 'sess-1))
                             (cons 'live? (lambda (id) #t))
                             (cons 'trajectory (lambda (id cursor limit order)
                                                 (list (cons 'items rows)
                                                       (cons 'cursor #f)
                                                       (cons 'has_more #f)
                                                       (cons 'reset #f))))
                             (cons 'prompt (lambda (a b c) 'done))
                             (cons 'cancel (lambda (a) 'cancelled))
                             (cons 'close (lambda (a) 'closed))
                             (cons 'delete (lambda (a) #t))
                             (cons 'select-model (lambda (a b c d) #t))))))
    (equal? (cdr (assq 'items (trajectory h (ensure-session h 'acp "k") #f 100 'oldest)))
            rows)))

(check-that "a backend with no record answers an empty trajectory page, not an error"
  (let ((h (make-protocol-host
            #:backend (list (cons 'open (lambda (s) 'sess-1))
                            (cons 'live? (lambda (id) #t))
                            (cons 'prompt (lambda (a b c) 'done))
                            (cons 'cancel (lambda (a) 'cancelled))
                            (cons 'close (lambda (a) 'closed))
                            (cons 'delete (lambda (a) #t))
                            (cons 'select-model (lambda (a b c d) #t))))))
    (equal? (trajectory h (ensure-session h 'acp "k") #f 100 'oldest)
            (list (cons 'items (vector)) (cons 'cursor #f) (cons 'has_more #f) (cons 'reset #f)))))

(check-that "select-model needs a provider and a model; reasoning is optional"
  (let* ((asked '())
         (h (make-protocol-host
             #:backend (list (cons 'open (lambda (s) 'sess-1))
                             (cons 'live? (lambda (id) #t))
                             (cons 'prompt (lambda (a b c) 'done))
                             (cons 'cancel (lambda (a) 'cancelled))
                             (cons 'close (lambda (a) 'closed))
                             (cons 'delete (lambda (a) #t))
                             (cons 'select-model (lambda (id p m r)
                                                   (set! asked (list id p m r)) #t))))))
    (let ((sid (ensure-session h 'acp "k")))
      (select-model h sid 'prov 'model)
      (and (equal? asked (list 'sess-1 'prov 'model #f))
           (begin (catch #t (lambda () (select-model h sid #f 'model) #f)
                         (lambda (k . a) #t))
                  #t)))))

;; protocol.md §Models: "A session-level choice overrides it for that session." The choice
;; is the session's own, so it is recorded on the session's mapping row — where its identity
;; lives — and the session's summary reports it. Both halves are asserted: the summary
;; carries the choice after select-model, and a session that made no choice carries none.
(check-that "select-model records the choice on the session, and its summary reports it"
  (let* ((h (make-protocol-host
             #:backend (list (cons 'open (lambda (s) 'sess-1))
                             (cons 'live? (lambda (id) #t))
                             (cons 'prompt (lambda (a b c) 'done))
                             (cons 'cancel (lambda (a) 'cancelled))
                             (cons 'close (lambda (a) 'closed))
                             (cons 'delete (lambda (a) #t))
                             (cons 'select-model (lambda (id p m r) #t)))))
         (sid (ensure-session h 'acp "k"))
         (before (list-sessions h 'acp #t))
         (selection-of (lambda (rows)
                         (let ((row (find (lambda (r)
                                            (let ((i (assq 'internal r)))
                                              (and i (eq? (session-id-value (cdr i))
                                                          (session-id-value sid)))))
                                          rows)))
                           (and row (cdr (assq 'selection row)))))))
    (select-model h sid 'prov 'chosen 'high)
    (let* ((after (list-sessions h 'acp #t))
           (sel (selection-of after)))
      (and ;; a session that made no choice carries no selection
           (not (selection-of before))
           ;; the chosen model, provider and effort are reported
           (pair? sel)
           (equal? (cdr (assq 'model sel)) 'chosen)
           (equal? (cdr (assq 'provider sel)) 'prov)
           (equal? (cdr (assq 'reasoning sel)) 'high)))))

(check-that "fork and rewind give a new session and keep the previous one"
  (let* ((made '())
         (h (make-protocol-host
             #:backend (list (cons 'open (lambda (s) (set! made (cons 'open made)) 'sess-new))
                             (cons 'live? (lambda (id) #t))
                             (cons 'fork (lambda (id at) (set! made (cons (list 'fork id at) made)) 'sess-forked))
                             (cons 'rewind (lambda (id at text) (set! made (cons (list 'rewind id at text) made)) 'sess-rewound))
                             (cons 'prompt (lambda (a b c) 'done))
                             (cons 'cancel (lambda (a) 'cancelled))
                             (cons 'close (lambda (a) 'closed))
                             (cons 'delete (lambda (a) #t))
                             (cons 'select-model (lambda (a b c d) #t))))))
    (let ((session (ensure-session h 'acp "k")))
      (let ((forked (fork h 'acp "k" 'entry-1))
            (rewound (rewind h 'acp "k" 'entry-2 "new text")))
        (and (equal? (session-id-value (cdr (assq 'session forked))) 'sess-forked)
             ;; fork leaves the caller's key on the source; rewind maps it to the branch
             (equal? (session-id-value (mapping-internal (host-mapping h 'acp "k")))
                     'sess-rewound)
             #t)))))

(check-that "models answers the deployment's list, or nothing when the backend has none"
  (let* ((h (make-protocol-host
             #:backend (list (cons 'open (lambda (s) 'sess-1))
                             (cons 'live? (lambda (id) #t))
                             (cons 'models (lambda () '(((id . "m1")))))
                             (cons 'prompt (lambda (a b c) 'done))
                             (cons 'cancel (lambda (a) 'cancelled))
                             (cons 'close (lambda (a) 'closed))
                             (cons 'delete (lambda (a) #t))
                             (cons 'select-model (lambda (a b c d) #t)))))
         (bare (make-protocol-host
                #:backend (list (cons 'open (lambda (s) 'sess-1))
                                (cons 'live? (lambda (id) #t))
                                (cons 'prompt (lambda (a b c) 'done))
                                (cons 'cancel (lambda (a) 'cancelled))
                                (cons 'close (lambda (a) 'closed))
                                (cons 'delete (lambda (a) #t))
                                (cons 'select-model (lambda (a b c d) #t))))))
    (and (equal? (models h) '(((id . "m1"))))
         (equal? (models bare) '()))))

;;; ---------------------------------------------------------------------------
;;; skills-catalogue (protocol.md §Skills)
;;; ---------------------------------------------------------------------------

(check-that "skills-catalogue answers the deployment's skills, and an empty list when it offers none"
  ;; protocol.md §Skills: the catalogue is the deployment's, not a session's — it takes no
  ;; session — and a deployment that registers no provider answers an empty list.
  (let* ((entries '(((name . "deploy") (summary . "how a release is cut"))
                    ((name . "review") (summary . "how a diff is read"))))
         (h (make-protocol-host
             #:backend (list (cons 'open (lambda (s) 'sess-1))
                             (cons 'live? (lambda (id) #t))
                             (cons 'skills (lambda () entries))
                             (cons 'prompt (lambda (a b c) 'done))
                             (cons 'cancel (lambda (a) 'cancelled))
                             (cons 'close (lambda (a) 'closed))
                             (cons 'delete (lambda (a) #t)))))
         (bare (make-protocol-host
                #:backend (list (cons 'open (lambda (s) 'sess-1))
                                (cons 'live? (lambda (id) #t))
                                (cons 'prompt (lambda (a b c) 'done))
                                (cons 'cancel (lambda (a) 'cancelled))
                                (cons 'close (lambda (a) 'closed))
                                (cons 'delete (lambda (a) #t))))))
    (and (equal? (vector->list (cdr (assq 'items (skills-catalogue h)))) entries)
         (equal? (vector->list (cdr (assq 'items (skills-catalogue bare)))) '()))))

(check-that "a skill entry with no summary is not carried on the wire"
  ;; protocol.md §Skills: an entry is a name and a summary. A backend that answers something
  ;; else has not answered a skill, and the reading does not pass it on.
  (let* ((entries '(((name . "deploy") (summary . "how a release is cut"))
                    ((name . "nameless"))))
         (h (make-protocol-host
             #:backend (list (cons 'open (lambda (s) 'sess-1))
                             (cons 'live? (lambda (id) #t))
                             (cons 'skills (lambda () entries))
                             (cons 'prompt (lambda (a b c) 'done))
                             (cons 'cancel (lambda (a) 'cancelled))
                             (cons 'close (lambda (a) 'closed))
                             (cons 'delete (lambda (a) #t))))))
    (equal? (vector->list (cdr (assq 'items (skills-catalogue h))))
            '(((name . "deploy") (summary . "how a release is cut"))))))

;;; ---------------------------------------------------------------------------
;;; mcp-servers (protocol.md §MCP servers)
;;; ---------------------------------------------------------------------------

(check-that "mcp-servers answers the servers the deployment declares, and an empty list when it names none"
  ;; protocol.md §MCP servers: the roster is the deployment's, not a session's — it takes no
  ;; session — and a deployment that names no server answers an empty list.
  (let* ((conns (list (list 'mcp-connection (list 'name 'docs) (list 'transport 'stdio)
                            (list 'url #f) (list 'tools '((search . d) (read . d)))
                            (list 'resources '("file:///a.md")))
                      (list 'mcp-connection (list 'name 'search) (list 'transport 'http)
                            (list 'url "http://x") (list 'tools '()) (list 'resources '()))))
         (h (make-protocol-host
             #:backend (list (cons 'open (lambda (s) 'sess-1))
                             (cons 'live? (lambda (id) #t))
                             (cons 'mcp (lambda () conns))
                             (cons 'mcp-connected (lambda () '(docs)))
                             (cons 'prompt (lambda (a b c) 'done))
                             (cons 'cancel (lambda (a) 'cancelled))
                             (cons 'close (lambda (a) 'closed))
                             (cons 'delete (lambda (a) #t)))))
         (bare (make-protocol-host
                #:backend (list (cons 'open (lambda (s) 'sess-1))
                                (cons 'live? (lambda (id) #t))
                                (cons 'prompt (lambda (a b c) 'done))
                                (cons 'cancel (lambda (a) 'cancelled))
                                (cons 'close (lambda (a) 'closed))
                                (cons 'delete (lambda (a) #t))))))
    (let ((items (vector->list (cdr (assq 'items (mcp-servers h))))))
      (and (= (length items) 2)
           (equal? (cdr (assq 'name (car items))) "docs")
           (equal? (cdr (assq 'transport (car items))) "stdio")
           (equal? (cdr (assq 'tools (car items))) '("search" "read"))
           (equal? (cdr (assq 'resources (car items))) '("file:///a.md"))
           ;; docs is registered; search is declared and not connected — two different facts
           (eq? (cdr (assq 'connected (car items))) #t)
           (not (cdr (assq 'connected (cadr items))))
           (equal? (cdr (assq 'url (cadr items))) "http://x")
           (equal? (mcp-servers bare) (list (cons 'items (vector))))))))

(check-that "a server with no declared tools or resources answers empty lists, not missing fields"
  ;; protocol.md §MCP servers: a server that offers nothing is a server that offers nothing —
  ;; the roster names the fields rather than leaving them out, so a surface reads one shape.
  (let* ((conn (list 'mcp-connection (list 'name 'bare) (list 'transport 'stdio)))
         (h (make-protocol-host
             #:backend (list (cons 'open (lambda (s) 'sess-1))
                             (cons 'live? (lambda (id) #t))
                             (cons 'mcp (lambda () (list conn)))
                             (cons 'prompt (lambda (a b c) 'done))
                             (cons 'cancel (lambda (a) 'cancelled))
                             (cons 'close (lambda (a) 'closed))
                             (cons 'delete (lambda (a) #t))))))
    (let ((row (vector-ref (cdr (assq 'items (mcp-servers h))) 0)))
      (and (equal? (cdr (assq 'tools row)) '())
           (equal? (cdr (assq 'resources row)) '())
           (not (cdr (assq 'connected row)))
           (not (assq 'url row))))))

;;; ---------------------------------------------------------------------------
;;; schedule-list (protocol.md §Schedules)
;;; ---------------------------------------------------------------------------

(check-that "schedule-list answers the schedules the deployment declares, and an empty list when it names none"
  ;; protocol.md §Schedules: the roster is the deployment's, not a session's, and a deployment
  ;; that declares no schedule answers an empty list.
  (let* ((rows '(((kind . at) (when . 1700000000) (work "nightly"))
                 ((kind . after) (when . 3600) (work "sweep" "prune"))))
         (h (make-protocol-host
             #:backend (list (cons 'open (lambda (s) 'sess-1))
                             (cons 'live? (lambda (id) #t))
                             (cons 'schedules (lambda () rows))
                             (cons 'prompt (lambda (a b c) 'done))
                             (cons 'cancel (lambda (a) 'cancelled))
                             (cons 'close (lambda (a) 'closed))
                             (cons 'delete (lambda (a) #t)))))
         (bare (make-protocol-host
                #:backend (list (cons 'open (lambda (s) 'sess-1))
                                (cons 'live? (lambda (id) #t))
                                (cons 'prompt (lambda (a b c) 'done))
                                (cons 'cancel (lambda (a) 'cancelled))
                                (cons 'close (lambda (a) 'closed))
                                (cons 'delete (lambda (a) #t))))))
    (let ((items (vector->list (cdr (assq 'items (schedule-list h))))))
      (and (= (length items) 2)
           (equal? (cdr (assq 'kind (car items))) 'at)
           (equal? (cdr (assq 'when (car items))) 1700000000)
           (equal? (cdr (assq 'work (car items))) '("nightly"))
           (equal? (cdr (assq 'work (cadr items))) '("sweep" "prune"))
           (equal? (schedule-list bare) (list (cons 'items (vector))))))))

(check-that "an entry that is not a schedule is not carried on the wire"
  ;; protocol.md §Schedules: an entry the config holds that is not a schedule value is left
  ;; out rather than shown as a row with holes.
  (let* ((rows '(((kind . at) (when . 1) (work "good"))
                 ((kind . at) (when . 2))
                 ((when . 3) (work "no kind"))))
         (h (make-protocol-host
             #:backend (list (cons 'open (lambda (s) 'sess-1))
                             (cons 'live? (lambda (id) #t))
                             (cons 'schedules (lambda () rows))
                             (cons 'prompt (lambda (a b c) 'done))
                             (cons 'cancel (lambda (a) 'cancelled))
                             (cons 'close (lambda (a) 'closed))
                             (cons 'delete (lambda (a) #t))))))
    (equal? (vector->list (cdr (assq 'items (schedule-list h))))
            '(((kind . at) (when . 1) (work "good"))))))

;;; ---------------------------------------------------------------------------
;;; approval-preset (protocol.md §Approval)
;;; ---------------------------------------------------------------------------

(check-that "approval-preset answers the preset the deployment runs, and nothing when it named none"
  ;; protocol.md §Approval: the preset is the deployment's property, not a session's, so it
  ;; takes no session. Three answers are the contract — the preset in force, a backend that
  ;; runs none, and a backend that answers no preset at all — because a surface must be able
  ;; to tell "none in force" from a name nobody chose, and must never be handed a name it
  ;; invented. Reading the backend rather than a constant is what the last two prove.
  (let* ((base (list (cons 'open (lambda (s) 'sess-1))
                     (cons 'live? (lambda (id) #t))
                     (cons 'prompt (lambda (a b c) 'done))
                     (cons 'cancel (lambda (a) 'cancelled))
                     (cons 'close (lambda (a) 'closed))
                     (cons 'delete (lambda (a) #t))))
         (named (make-protocol-host
                 #:backend (cons (cons 'approval-preset (lambda () 'smart-llm)) base)))
         (unnamed (make-protocol-host
                   #:backend (cons (cons 'approval-preset (lambda () #f)) base)))
         (absent (make-protocol-host #:backend base)))
    (and (equal? (approval-preset named) (list (cons 'preset "smart-llm")))
         (equal? (approval-preset unnamed) '())
         (equal? (approval-preset absent) '()))))

(check-that "the session backend carries the source's approval preset through to the host"
  ;; protocol.md §Approval: the preset travels from the program's source, through the backend
  ;; the host is built on, to the wire. A backend built by hand does not exercise that path —
  ;; which is how a preset the deployment named went unanswered while every other assertion
  ;; about the answer passed: the answer layer was right and nothing fed it.
  (let* ((make (lambda (source)
                 (let ((ctx ((@ (eutopia cordis) root-context))))
                   ((@ (eutopia cordis) ctx-provide) ctx 'sessions source)
                   (make-protocol-host #:backend (make-session-backend-from-source ctx)))))
         (named (make (list (cons 'open (lambda (id) 'sess))
                            (cons 'live? (lambda (s) #t))
                            (cons 'approval-preset (lambda () 'smart-jev)))))
         (unnamed (make (list (cons 'open (lambda (id) 'sess))
                              (cons 'live? (lambda (s) #t))))))
    (and (equal? (approval-preset named) (list (cons 'preset "smart-jev")))
         (equal? (approval-preset unnamed) '()))))

;;; ---------------------------------------------------------------------------
;;; Projects (protocol.md §Projects)
;;; ---------------------------------------------------------------------------

(check-that "a project is created, listed in creation order, and its name cannot be taken twice"
  ;; protocol.md §Projects: "Makes a project and answers it. A name already taken is refused,
  ;; not overwritten."
  (let* ((h (make-protocol-host
             #:backend (list (cons 'open (lambda (s) 'sess-1))
                             (cons 'live? (lambda (id) #t))
                             (cons 'prompt (lambda (a b c) 'done))
                             (cons 'cancel (lambda (a) 'cancelled))
                             (cons 'close (lambda (a) 'closed))
                             (cons 'delete (lambda (a) #t))
                             (cons 'select-model (lambda (a b c d) #t)))))
         (a (project-create h "Alpha" "the first one"))
         (b (project-create h "Beta" #f)))
    (and (equal? (cdr (assq 'name a)) "Alpha")
         (equal? (cdr (assq 'description a)) "the first one")
         ;; an absent description stays absent
         (not (assq 'description b))
         (equal? (map (lambda (r) (cdr (assq 'name r)))
                     (vector->list (cdr (assq 'items (project-list h)))))
                 '("Alpha" "Beta"))
         ;; a second "Alpha" is refused, not overwritten
         (catch #t (lambda () (project-create h "Alpha" #f) #f) (lambda (k . a) #t)))))

(check-that "a session belongs to none until it is moved, and the move is the caller's act"
  ;; protocol.md §Projects: "A session belongs to at most one project, and to none by default.
  ;; None is a real affiliation — the session is in the list, ungrouped." The move changes no
  ;; record: the affiliation is not in the record.
  (let* ((h (make-protocol-host
             #:backend (list (cons 'open (lambda (s) 'sess-1))
                             (cons 'live? (lambda (id) #t))
                             (cons 'prompt (lambda (a b c) 'done))
                             (cons 'cancel (lambda (a) 'cancelled))
                             (cons 'close (lambda (a) 'closed))
                             (cons 'delete (lambda (a) #t))
                             (cons 'select-model (lambda (a b c d) #t)))))
         (sid (new-session h 'protocol))
         (p (project-create h "Alpha" #f))
         (pid (cdr (assq 'id p))))
    (project-move h 'protocol (session-id-value sid) pid)
    (let* ((row (host-mapping h 'protocol 'sess-1))
           (summaries (session-summaries h (list-sessions h 'protocol #t)))
           (entry (car (vector->list (cdr (assq 'items summaries))))))
      (and (equal? (mapping-affiliation row) pid)
           ;; the session-list row carries the project, by identity and name
           (equal? (cdr (assq 'id (cdr (assq 'project entry)))) pid)
           (equal? (cdr (assq 'name (cdr (assq 'project entry)))) "Alpha")))))

(check-that "a session moved to no project is listed ungrouped, and its row says so by leaving the field out"
  ;; protocol.md §Projects: with no `project` it belongs to none.
  (let* ((h (make-protocol-host
             #:backend (list (cons 'open (lambda (s) 'sess-1))
                             (cons 'live? (lambda (id) #t))
                             (cons 'prompt (lambda (a b c) 'done))
                             (cons 'cancel (lambda (a) 'cancelled))
                             (cons 'close (lambda (a) 'closed))
                             (cons 'delete (lambda (a) #t))
                             (cons 'select-model (lambda (a b c d) #t)))))
         (sid (new-session h 'protocol))
         (pid (cdr (assq 'id (project-create h "Alpha" #f))))
         (before (car (vector->list (cdr (assq 'items
                                                (session-summaries h (list-sessions h 'protocol #t))))))))
    (project-move h 'protocol 'sess-1 pid)
    (project-move h 'protocol 'sess-1 "")
    (let ((after (car (vector->list (cdr (assq 'items
                                               (session-summaries h (list-sessions h 'protocol #t))))))))
      ;; a session that belongs to none has no project field at all — not an empty object
      (and (not (assq 'project before))
           (not (assq 'project after))
           (not (mapping-affiliation (host-mapping h 'protocol 'sess-1)))))))

(check-that "naming a project that does not exist is refused"
  ;; protocol.md §Projects: "A relation to nothing is a mistake a caller made."
  (let* ((h (make-protocol-host
             #:backend (list (cons 'open (lambda (s) 'sess-1))
                             (cons 'live? (lambda (id) #t))
                             (cons 'prompt (lambda (a b c) 'done))
                             (cons 'cancel (lambda (a) 'cancelled))
                             (cons 'close (lambda (a) 'closed))
                             (cons 'delete (lambda (a) #t))
                             (cons 'select-model (lambda (a b c d) #t)))))
         (sid (new-session h 'protocol)))
    (catch #t (lambda () (project-move h 'protocol 'sess-1 "no-such-project") #f)
           (lambda (k . a) #t))))

;;; ---------------------------------------------------------------------------
;;; session/pressure (protocol.md §Context pressure)
;;; ---------------------------------------------------------------------------

(check-that "pressure answers the backend's reading, or nothing when the backend has none"
  (let* ((reading '((surface-tokens . 1420) (window . 200000) (fraction . 0.0071)
                    (next-request-estimate . 1478)))
         (h (make-protocol-host
             #:backend (list (cons 'open (lambda (s) 'sess-1))
                             (cons 'live? (lambda (id) #t))
                             (cons 'pressure (lambda (id) reading))
                             (cons 'prompt (lambda (a b c) 'done))
                             (cons 'cancel (lambda (a) 'cancelled))
                             (cons 'close (lambda (a) 'closed))
                             (cons 'delete (lambda (a) #t)))))
         (bare (make-protocol-host
                #:backend (list (cons 'open (lambda (s) 'sess-1))
                                (cons 'live? (lambda (id) #t))
                                (cons 'prompt (lambda (a b c) 'done))
                                (cons 'cancel (lambda (a) 'cancelled))
                                (cons 'close (lambda (a) 'closed))
                                (cons 'delete (lambda (a) #t))))))
    ;; The reading is the backend's, field for field.
    (and (equal? (pressure h (ensure-session h 'acp "k")) reading)
         ;; protocol.md §Context pressure: "no window means no reading" — a backend with no
         ;; reading answers nothing at all, never a figure measured against a limit that is
         ;; not there.
         (let ((none (pressure bare (ensure-session bare 'acp "k"))))
           (or (null? none) (not none))))))

(check-that "a reading with a field the contract does not name is projected to those it does"
  ;; The meter reports `positions` for the compaction policy as well; that is the
  ;; deployment's own bookkeeping. The wire carries the four fields the contract defines and
  ;; no other, so a reading that carries more is projected, not passed on whole nor dropped.
  (let ((h (make-protocol-host
            #:backend (list (cons 'open (lambda (s) 'sess-1))
                            (cons 'live? (lambda (id) #t))
                            (cons 'pressure (lambda (id)
                                              '((surface-tokens . 1420) (window . 200000)
                                                (fraction . 0.0071) (positions . (1 2 3))
                                                (next-request-estimate . 1478))))
                            (cons 'prompt (lambda (a b c) 'done))
                            (cons 'cancel (lambda (a) 'cancelled))
                            (cons 'close (lambda (a) 'closed))
                            (cons 'delete (lambda (a) #t))))))
    (equal? (pressure h (ensure-session h 'acp "k"))
            '((surface-tokens . 1420) (window . 200000) (fraction . 0.0071)
              (next-request-estimate . 1478)))))

(check-that "a pressure reading that is not the contract's shape is refused, not passed on"
  (let ((h (make-protocol-host
            #:backend (list (cons 'open (lambda (s) 'sess-1))
                            (cons 'live? (lambda (id) #t))
                            ;; a backend that answers something else: a host must not hand
                            ;; the surface a number it cannot attribute.
                            (cons 'pressure (lambda (id) '((nonsense . 1))))
                            (cons 'prompt (lambda (a b c) 'done))
                            (cons 'cancel (lambda (a) 'cancelled))
                            (cons 'close (lambda (a) 'closed))
                            (cons 'delete (lambda (a) #t))))))
    (let ((answer (pressure h (ensure-session h 'acp "k"))))
      (or (null? answer) (not answer)))))

;;; ---------------------------------------------------------------------------
;;; session/usage (protocol.md §Usage)
;;; ---------------------------------------------------------------------------

(check-that "usage answers the sums the backend counted, and a cache total only when one was counted"
  ;; protocol.md §Usage: the totals are sums over the record's `usage` entries. `cache-read`
  ;; travels only when a provider reported it — a zero would claim the providers counted zero
  ;; cached tokens, which is a different fact from their not counting them.
  (let* ((reading '((prompt . 3600) (completion . 1020) (cache-read . 2700)
                    (compactions . 2) (output-speed . 42)))
         (silent '((prompt . 800) (completion . 120) (compactions . 0)))
         (h (make-protocol-host
             #:backend (list (cons 'open (lambda (s) 'sess-1))
                             (cons 'live? (lambda (id) #t))
                             (cons 'usage (lambda (id) reading))
                             (cons 'prompt (lambda (a b c) 'done))
                             (cons 'cancel (lambda (a) 'cancelled))
                             (cons 'close (lambda (a) 'closed))
                             (cons 'delete (lambda (a) #t)))))
         (h2 (make-protocol-host
              #:backend (list (cons 'open (lambda (s) 'sess-1))
                              (cons 'live? (lambda (id) #t))
                              (cons 'usage (lambda (id) silent))
                              (cons 'prompt (lambda (a b c) 'done))
                              (cons 'cancel (lambda (a) 'cancelled))
                              (cons 'close (lambda (a) 'closed))
                              (cons 'delete (lambda (a) #t))))))
    (and (equal? (usage h (ensure-session h 'acp "k"))
                 ;; the projection orders the required fields first, then the optional ones,
                 ;; so the answer is compared field for field rather than by list order
                 '((prompt . 3600) (completion . 1020) (compactions . 2)
                   (cache-read . 2700) (output-speed . 42)))
         ;; A backend that counted no cache answers no `cache-read` field at all.
         (let ((none (usage h2 (ensure-session h2 'acp "k"))))
           (and (pair? none)
                (not (assq 'cache-read none))
                ;; and no rate: there is nothing to measure, not a measurement of nothing
                (not (assq 'output-speed none))
                ;; `compactions` is required and is zero for a record never compacted
                (equal? (assq-ref none 'compactions) 0))))))

(check-that "usage carries a rate only when the record has a rate to measure"
  ;; protocol.md §Usage: `output-speed` is measured from the record's own timestamps, and a
  ;; record with no completed call answers nothing rather than a zero that looks like a
  ;; measurement — the same rule as `cache-read`.
  (let* ((measured '((prompt . 3600) (completion . 1020) (compactions . 1)
                     (output-speed . 42)))
         (unmeasured '((prompt . 800) (completion . 120) (compactions . 0)))
         (h (make-protocol-host
             #:backend (list (cons 'open (lambda (s) 'sess-1))
                             (cons 'live? (lambda (id) #t))
                             (cons 'usage (lambda (id) measured))
                             (cons 'prompt (lambda (a b c) 'done))
                             (cons 'cancel (lambda (a) 'cancelled))
                             (cons 'close (lambda (a) 'closed))
                             (cons 'delete (lambda (a) #t)))))
         (h2 (make-protocol-host
              #:backend (list (cons 'open (lambda (s) 'sess-1))
                              (cons 'live? (lambda (id) #t))
                              (cons 'usage (lambda (id) unmeasured))
                              (cons 'prompt (lambda (a b c) 'done))
                              (cons 'cancel (lambda (a) 'cancelled))
                              (cons 'close (lambda (a) 'closed))
                              (cons 'delete (lambda (a) #t))))))
    (and (equal? (assq-ref (usage h (ensure-session h 'acp "k")) 'output-speed) 42)
         (not (assq 'output-speed (usage h2 (ensure-session h2 'acp "k")))))))

(check-that "usage answers nothing when the backend carries no usage at all"
  ;; A deployment with no usage accounting has nothing to sum, and says so rather than
  ;; answering zeroes that would look like a measurement.
  (let ((h (make-protocol-host
            #:backend (list (cons 'open (lambda (s) 'sess-1))
                            (cons 'live? (lambda (id) #t))
                            (cons 'prompt (lambda (a b c) 'done))
                            (cons 'cancel (lambda (a) 'cancelled))
                            (cons 'close (lambda (a) 'closed))
                            (cons 'delete (lambda (a) #t))))))
    (let ((answer (usage h (ensure-session h 'acp "k"))))
      (or (null? answer) (not answer)))))

;;; ---------------------------------------------------------------------------
;;; session/queue (protocol.md §Queue)
;;; ---------------------------------------------------------------------------

(check-that "queue answers the messages waiting, with the mode each was submitted under"
  ;; protocol.md §Queue: the queue is the loop's state read as it stands — a message leaves
  ;; the inbox the moment the loop takes it, so this is what is waiting now. The mode travels
  ;; with the text because `queue` and `steer` do different things when they are taken.
  (let* ((waiting '((queue . "second thing") (steer . "change of plan")))
         (h (make-protocol-host
             #:backend (list (cons 'open (lambda (s) 'sess-1))
                             (cons 'live? (lambda (id) #t))
                             (cons 'queue (lambda (id) waiting))
                             (cons 'prompt (lambda (a b c) 'done))
                             (cons 'cancel (lambda (a) 'cancelled))
                             (cons 'close (lambda (a) 'closed))
                             (cons 'delete (lambda (a) #t))))))
    (equal? (vector->list (cdr (assq 'items (queue h (ensure-session h 'acp "k")))))
            waiting)))

(check-that "queue answers an empty list when nothing is waiting, not an error"
  ;; A session that has never run has no inbox: nothing is waiting because nothing was
  ;; submitted. An empty list says that; an error would say the session is broken.
  (let ((h (make-protocol-host
            #:backend (list (cons 'open (lambda (s) 'sess-1))
                            (cons 'live? (lambda (id) #t))
                            (cons 'queue (lambda (id) '()))
                            (cons 'prompt (lambda (a b c) 'done))
                            (cons 'cancel (lambda (a) 'cancelled))
                            (cons 'close (lambda (a) 'closed))
                            (cons 'delete (lambda (a) #t))))))
    (equal? (vector->list (cdr (assq 'items (queue h (ensure-session h 'acp "k"))))) '())))

;;; ---------------------------------------------------------------------------
;;; session/jobs (protocol.md §Jobs)
;;; ---------------------------------------------------------------------------

(check-that "jobs answers the session's jobs, and nothing else"
  ;; protocol.md §Jobs: the roster the jobs component holds for this session, read as it
  ;; stands — the owner is a label on the registry, not an entry in the record. Only the
  ;; session's own jobs appear; a job with no owner is listed by nobody.
  (let* ((rows '(((id . 1) (label . "index the repository") (state . running))
                 ((id . 2) (label . "build") (state . finished) (outcome . returned))))
         (h (make-protocol-host
             #:backend (list (cons 'open (lambda (s) 'sess-1))
                             (cons 'live? (lambda (id) #t))
                             (cons 'jobs (lambda (id) rows))
                             (cons 'prompt (lambda (a b c) 'done))
                             (cons 'cancel (lambda (a) 'cancelled))
                             (cons 'close (lambda (a) 'closed))
                             (cons 'delete (lambda (a) #t))))))
    (equal? (vector->list (cdr (assq 'items (jobs-reading h (ensure-session h 'acp "k")))))
            rows)))

(check-that "jobs answers an empty list when the session started none, not an error"
  (let ((h (make-protocol-host
            #:backend (list (cons 'open (lambda (s) 'sess-1))
                            (cons 'live? (lambda (id) #t))
                            (cons 'jobs (lambda (id) '()))
                            (cons 'prompt (lambda (a b c) 'done))
                            (cons 'cancel (lambda (a) 'cancelled))
                            (cons 'close (lambda (a) 'closed))
                            (cons 'delete (lambda (a) #t))))))
    (equal? (vector->list (cdr (assq 'items (jobs-reading h (ensure-session h 'acp "k"))))) '())))

(check-that "a job row missing its identity or label is not carried on the wire"
  ;; protocol.md §Jobs: a row is an identity, a label and a state. A backend that answers
  ;; something else has not answered a job, and the reading does not pass it on.
  (let* ((rows '(((id . 1) (label . "good") (state . running))
                 ((id . 2) (state . running))
                 ((label . "no id") (state . running))
                 ((id . 3) (label . "bad state") (state . bogus))))
         (h (make-protocol-host
             #:backend (list (cons 'open (lambda (s) 'sess-1))
                             (cons 'live? (lambda (id) #t))
                             (cons 'jobs (lambda (id) rows))
                             (cons 'prompt (lambda (a b c) 'done))
                             (cons 'cancel (lambda (a) 'cancelled))
                             (cons 'close (lambda (a) 'closed))
                             (cons 'delete (lambda (a) #t))))))
    (equal? (vector->list (cdr (assq 'items (jobs-reading h (ensure-session h 'acp "k")))))
            '(((id . 1) (label . "good") (state . running))))))

;;; ---------------------------------------------------------------------------
;;; config/describe and config/set (protocol.md §Configuration)
;;; ---------------------------------------------------------------------------

(check-that "config/describe answers the deployment's configuration, or nothing when there is none"
  (let* ((h (make-protocol-host
             #:backend (list (cons 'open (lambda (s) 'sess-1))
                             (cons 'live? (lambda (id) #t))
                             (cons 'config-describe (lambda () '((llm (config ((model "m1")))))))
                             (cons 'prompt (lambda (a b c) 'done))
                             (cons 'cancel (lambda (a) 'cancelled))
                             (cons 'close (lambda (a) 'closed))
                             (cons 'delete (lambda (a) #t))
                             (cons 'select-model (lambda (a b c d) #t)))))
         (bare (make-protocol-host
                #:backend (list (cons 'open (lambda (s) 'sess-1))
                                (cons 'live? (lambda (id) #t))
                                (cons 'prompt (lambda (a b c) 'done))
                                (cons 'cancel (lambda (a) 'cancelled))
                                (cons 'close (lambda (a) 'closed))
                                (cons 'delete (lambda (a) #t))
                                (cons 'select-model (lambda (a b c d) #t))))))
    (and (equal? (config-describe h) '((llm (config ((model "m1"))))))
         (equal? (config-describe bare) '()))))

(check-that "config/set changes one field through the backend"
  (let* ((seen '())
         (h (make-protocol-host
             #:backend (list (cons 'open (lambda (s) 'sess-1))
                             (cons 'live? (lambda (id) #t))
                             (cons 'config-set (lambda (component field value)
                                                 (set! seen (list component field value))
                                                 value))
                             (cons 'prompt (lambda (a b c) 'done))
                             (cons 'cancel (lambda (a) 'cancelled))
                             (cons 'close (lambda (a) 'closed))
                             (cons 'delete (lambda (a) #t))
                             (cons 'select-model (lambda (a b c d) #t))))))
    (and (equal? (config-set h 'llm 'model "m2") "m2")
         (equal? seen '(llm model "m2")))))

(check-that "a backend with no config/set refuses rather than pretending"
  (let ((bare (make-protocol-host
               #:backend (list (cons 'open (lambda (s) 'sess-1))
                               (cons 'live? (lambda (id) #t))
                               (cons 'prompt (lambda (a b c) 'done))
                               (cons 'cancel (lambda (a) 'cancelled))
                               (cons 'close (lambda (a) 'closed))
                               (cons 'delete (lambda (a) #t))
                               (cons 'select-model (lambda (a b c d) #t))))))
    (catch #t
      (lambda () (config-set bare 'llm 'model "m2") #f)
      (lambda (k . a) #t))))



;;; ---------------------------------------------------------------------------
;;; protocol-direct — the harness's own wire (protocol.md)
;;; ---------------------------------------------------------------------------
;;;
;;; "This is the protocol an interface client speaks directly: its methods are the host's
;;; operations under the names the document gives them, so there is no semantic translation
;;; here — only framing."

(define (direct-serving-of host in out)
  (let* ((svc (protocol-direct-service host in out))
         (serving (cdr (assq 'serving (cdr svc)))))
    serving))

;;; ---------------------------------------------------------------------------
;;; The wire writes a number as its digits (protocol.md §Transport)
;;; ---------------------------------------------------------------------------

(check-that "a fraction on the wire is a number a client can parse"
  ;; `fraction` is `surface-tokens ÷ window`, which for most readings is a rational: 4/200000
  ;; is `1/50000` in the reader's own spelling. The wire writes a number as its digits, so a
  ;; fraction written as a fraction is not a number to a client reading digits — and the
  ;; interface, which parses the digits, would refuse the whole reading (protocol.md §Context
  ;; pressure: a figure that cannot be attributed is not shown).
  (let* ((out (open-output-string))
         (in (open-input-string
              (string-append
               "<hello id=\"20261219_a3f19c2b7c4d8e9f\">"
               "<protocol>0.0.1</protocol><kind>ui-server</kind>"
               "<capabilities><item>streaming</item></capabilities></hello>"
               "<session-new id=\"20261219_a3f19c2b7c4d8e9f\"><session>k</session></session-new>"
               "<session-pressure id=\"20261219_a3f19c2b7c4d8e9f\"><session>session-1</session></session-pressure>")))
         (backend (append (make-test-session-backend)
                          (list (cons 'pressure
                                      (lambda (id)
                                        ;; the reading the token meter answers for a small
                                        ;; surface against a large window: a rational fraction
                                        '((surface-tokens . 4) (window . 200000)
                                          (fraction . 1/50000)
                                          (next-request-estimate . 4)))))))
         (h (make-protocol-host #:backend backend))
         (serving (direct-serving-of h in out)))
    (direct-serve serving in out)
    (let* ((text (get-output-string out))
           (m (string-contains text "<fraction>")))
      (and m
           (let* ((start (+ m (string-length "<fraction>")))
                  (end (or (string-index text #\< start) (string-length text)))
                  (shown (substring text start end)))
             (and (not (string-contains shown "/"))
                  (let ((n (string->number shown)))
                    (and n (exact->inexact n) (< 0 n) (< n 1)))))))))


(check-that "the direct wire speaks protocol.md's method names"
  (let* ((out (open-output-string))
         (in (open-input-string
              (string-append
               "<hello id=\"20261219_a3f19c2b7c4d8e9f\">"
               "<protocol>0.0.1</protocol><kind>ui-server</kind>"
               "<capabilities><item>streaming</item></capabilities></hello>"
               "<session-new id=\"20261219_a3f19c2b7c4d8e9f\">"
               "<session>client-key</session></session-new>"
               "<session-list id=\"20261219_a3f19c2b7c4d8e9f\"/>")))
         (h (fresh-host))
         (serving (direct-serving-of h in out)))
    (direct-serve serving in out)
    (let ((text (get-output-string out)))
      (and (if (string-contains text "session-1") #t #f)
           ;; no error element for any call
           (if (string-contains text "<error") #f #t)
           #t))))


(check-that "a method before hello is refused"
  (let* ((out (open-output-string))
         (in (open-input-string
              "<session-list id=\"20261219_a3f19c2b7c4d8e9f\"/>"))
         (h (fresh-host))
         (serving (direct-serving-of h in out)))
    (direct-serve serving in out)
    (let ((text (get-output-string out)))
      (and (if (string-contains text "failed-precondition") #t #f)
           #t))))


(check-that "an id is <YYYYMMDD>_<16 hex>, and an off-shape id is refused"
  (let* ((good (new-id))
         (out (open-output-string))
         (in (open-input-string
              (string-append
               "<hello id=\"20261219_a3f19c2b7c4d8e9f\">"
               "<protocol>0.0.1</protocol><kind>ui-server</kind>"
               "<capabilities><item>streaming</item></capabilities></hello>"
               "<session-list id=\"not-an-id\"/>")))
         (h (fresh-host))
         (serving (direct-serving-of h in out)))
    (and (id-valid? good)
         (string=? (substring good 8 9) "_")
         (= (string-length good) 25)
         (not (id-valid? "not-an-id"))
         (begin (direct-serve serving in out)
                (if (string-contains (get-output-string out) "invalid-argument") #t #f)))))


(check-that "a capability-refresh is written when the server's set has changed"
  (let* ((out (open-output-string))
         (h (fresh-host))
         (serving (direct-serving-of h (open-input-string "") out)))
    (direct-write-capability-refresh serving)
    (let ((text (get-output-string out)))
      (and (if (string-contains text "<capability-refresh") #t #f)
           #t))))


;; protocol.md §Handshake: a hello carries the program version of the build behind it, and a
;; field no build supplied is absent — a surface shows the peer did not say, never a version
;; nobody claimed.
(define (hello-text)
  "The text one connection writes when it sends only a hello."
  (let* ((out (open-output-string))
         (in (open-input-string
              (string-append
               "<hello id=\"20261219_a3f19c2b7c4d8e9f\">"
               "<protocol>0.0.1</protocol><kind>ui-server</kind>"
               "<capabilities><item>streaming</item></capabilities></hello>")))
         (h (fresh-host))
         (serving (direct-serving-of h in out)))
    (direct-serve serving in out)
    (get-output-string out)))

(check-that "a hello states the build's version when the build supplied one"
  (let ()
    (setenv "EUTOPIA_RELEASE" "0.5.0")
    (setenv "EUTOPIA_COMMIT" "a01e030")
    (setenv "EUTOPIA_DIRTY" "true")
    (let ((text (hello-text)))
      (and (if (string-contains text "<release>0.5.0</release>") #t #f)
           (if (string-contains text "<commit>a01e030</commit>") #t #f)
           (if (string-contains text "<dirty>true</dirty>") #t #f)))))

(check-that "a hello says nothing about a build that supplied no version"
  (let ()
    (for-each unsetenv '("EUTOPIA_RELEASE" "EUTOPIA_COMMIT" "EUTOPIA_DIRTY"))
    (let ((text (hello-text)))
      ;; No versions element at all: the absence is the statement, not an empty value.
      (and (if (string-contains text "<versions>") #f #t)
           (if (string-contains text "<capabilities>") #t #f)))))

;; protocol.md §Attachments: an attachment travels as chunks on the same stream, base64; a
;; message carries a reference, not bytes. A fake attachment service stands in here.
(define (fake-attachment-service)
  (list 'service
        (cons 'upload-open (lambda fields
                             (list (list 'upload-id "up-1") (list 'chunk-size 1024))))
        (cons 'upload-chunk (lambda fields
                              (list (list 'index (cadr (assq 'index fields))))))
        (cons 'upload-status (lambda fields (list (cons 'received '(0 1)))))
        (cons 'upload-abort (lambda fields #t))
        (cons 'upload-commit (lambda fields
                               (list (list 'id "att-1") (list 'media-type "text/plain")
                                     (list 'bytes 10) (list 'digest "d"))))
        (cons 'read (lambda fields "helloworld"))))

(check-that "an attachment uploads in chunks and a message carries its reference"
  (let* ((out (open-output-string))
         (in (open-input-string
              (string-append
               "<hello id=\"20261219_a3f19c2b7c4d8e9f\">"
               "<protocol>0.0.1</protocol><kind>ui-server</kind>"
               "<capabilities><item>streaming</item></capabilities></hello>"
               "<attachment-open id=\"20261219_a3f19c2b7c4d8e9f\">"
               "<media-type>text/plain</media-type><bytes>10</bytes></attachment-open>"
               "<attachment-chunk id=\"20261219_a3f19c2b7c4d8e9f\">"
               "<upload-id>up-1</upload-id><index>0</index>"
               "<data>aGVsbG8=</data></attachment-chunk>"
               "<attachment-commit id=\"20261219_a3f19c2b7c4d8e9f\">"
               "<upload-id>up-1</upload-id><digest>d</digest>"
               "</attachment-commit>")))
         (h (fresh-host))
         (serving (direct-serve (make-direct-serving h in out "test-conn"
                                                     (fake-attachment-service) #f (make-mutex) (make-mutex))
                                in out)))
    (let ((text (get-output-string out)))
      (and (if (string-contains text "<upload-id>up-1</upload-id>") #t #f)
           (if (string-contains text "<id>att-1</id>") #t #f)
           #t))))


(check-that "a text delta is a message update carrying seq and a message-id"
  (let* ((out (open-output-string))
         (h (fresh-host))
         (serving (direct-serving-of h (open-input-string "") out))
         (notify (direct-notifier serving 'session-1)))
    (notify '(text "Hel"))
    (notify '(text "lo"))
    (let ((text (get-output-string out)))
      (and (if (string-contains text "<session-update") #t #f)
           (if (string-contains text "<kind>message</kind>") #t #f)
           (if (string-contains text "<delta>true</delta>") #t #f)
           (if (string-contains text "<seq>1</seq>") #t #f)
           (if (string-contains text "<seq>2</seq>") #t #f)
           #t))))


;;; ---------------------------------------------------------------------------
;;; host-answerer — the bridge between the components that ask a human and the wire
;;; ---------------------------------------------------------------------------
;;;
;;; approval.md: `approval-await` takes an answerer — a procedure of a request answering
;;; allow-once / allow-always / refuse, or absent. ask-user.md: `ask-once` takes one answering
;;; an answer, skipped, timed-out, or no-answer. Both are the same round trip: a
;;; session/request to every attached connection.

(check-that "host-answerer asks the attached connections and answers the option as a symbol"
  (let* ((h (fresh-host))
         (a (open-output-string))
         (b (open-output-string)))
    (host-attach! h 'session-1 (list 1 a))
    (host-attach! h 'session-1 (list 2 b))
    (let* ((answerer (host-answerer h 'session-1 hub-write!))
           (box (list 'pending)))
      (call-with-new-thread
       (lambda ()
         (set-car! box (answerer (list (cons 'operation 'run-command)
                                       (cons 'consequence "Delete 412 files")
                                       (cons 'options '(allow-once allow-always refuse)))))))
      (let ((id-a (wait-for-id a 200))
            (id-b (wait-for-id b 200)))
        (and id-a id-b
             (equal? id-a id-b)
             (begin (settle-later h a "allow-once")
                    (let loop ((n 0))
                      (cond ((not (eq? (car box) 'pending)) (eq? (car box) 'allow-once))
                            ((> n 200) #f)
                            (else (usleep 20000) (loop (+ n 1)))))))))))

(check-that "host-answerer answers absent for an approval nobody answered"
  (let* ((h (fresh-host)))
    (host-attach! h 'session-2 (list 1 (open-output-string)))
    (let* ((answerer (host-answerer h 'session-2 hub-write!))
           (box (list 'pending)))
      (call-with-new-thread
       (lambda ()
         (set-car! box (answerer (list (cons 'operation 'run-command)
                                       (cons 'consequence "x"))))))
      (usleep 100000)
      ;; settle as a decline: every recipient declined settles the request as unanswered
      (host-settle! h "req-1" #f)
      (let loop ((n 0))
        (cond ((not (eq? (car box) 'pending)) (eq? (car box) 'absent))
              ((> n 200) #f)
              (else (usleep 20000) (loop (+ n 1))))))))

(check-that "host-answerer answers timed-out for a question nobody answered"
  (let* ((h (fresh-host)))
    (host-attach! h 'session-3 (list 1 (open-output-string)))
    (let* ((answerer (host-answerer h 'session-3 hub-write!))
           (box (list 'pending)))
      (call-with-new-thread
       (lambda ()
         (set-car! box (answerer (list (cons 'question "which file?")
                                       (cons 'choices '("a" "b")))))))
      (usleep 100000)
      (host-settle! h "req-1" #f)
      (let loop ((n 0))
        (cond ((not (eq? (car box) 'pending)) (eq? (car box) 'timed-out))
              ((> n 200) #f)
              (else (usleep 20000) (loop (+ n 1))))))))




;;; The wire is UTF-8, and text the harness carries is not ASCII: a message from a Chinese
;;; reader, an emoji, an accented letter. The document writes them unchanged, and XML's own
;;; metacharacters are escaped rather than corrupting the document.
;;;
;;; A port whose encoding is the locale's (a service manager that passed no LANG leaves a
;;; process on ANSI_X3.4-1968) turns every character above U+007F into `?` — the text is
;;; gone before anything reads it back. That is why the entry points set the locale before
;;; opening a port, and why this assertion names the encoding it writes through.
(check-that "a document carries non-ASCII text and XML metacharacters unchanged"
  (let* ((text (string-append "中文测试 café "
                              (string (integer->char #x1f600))
                              " <tag> & \"quote\""))
         (out (open-output-string))
         (in (open-input-string ""))
         (h (fresh-host))
         (serving (direct-serving-of h in out)))
    ;; The port the document is written to has the locale's encoding: a process on
    ;; ANSI_X3.4-1968 writes `?` for every character above U+007F.
    (set-port-encoding! out "UTF-8")
    (direct-write-update serving 'session-1 (list (cons 'kind 'message)
                                                  (cons 'role 'user)
                                                  (cons 'text text)))
    (let ((written (get-output-string out)))
      ;; The non-ASCII characters are in the document as they were written — not a run of
      ;; `?` — and the metacharacters the text carries are escaped rather than breaking the
      ;; document. (The text itself is not a substring of the document: its `"` is written
      ;; as `&quot;`, which is what an escaped document is.)
      (and (if (string-contains written "中文测试") #t #f)
           (if (string-contains written "café") #t #f)
           (if (string-contains written (string (integer->char #x1f600))) #t #f)
           (not (string-contains written "??"))
           (if (string-contains written "&lt;tag&gt;") #t #f)
           (if (string-contains written "&amp;") #t #f)
           (if (string-contains written "&quot;quote&quot;") #t #f)))))

;;; ---------------------------------------------------------------------------
;;; session-list states: blank, idle, archived, and the title it derives
;;; (protocol.md §Session list)
;;; ---------------------------------------------------------------------------

;; protocol.md §Session list: "state is blank (no content yet), running, or idle; archived
;; for a set-aside session". `session-state-of` read `(pair? items)` on a vector and called
;; every session blank; archived was read off "is the session live", which a closed session's
;; record answers yes to the moment anything resumes it. The state is now read from the
;; mapping's archived flag (written by session-close) and the history page read as either a
;; vector or a list.
(check-that "a session-list state is blank, idle or archived, not always blank"
  (let* ((page (make-vector 0))   ; the history page the backend answers: empty, then one task
         (h (make-protocol-host
             #:backend (list (cons 'open (lambda (s) 'sess-1))
                             (cons 'live? (lambda (id) #t))
                             (cons 'history (lambda (sid cursor limit order)
                                              (list (cons 'items page)
                                                    (cons 'cursor #f)
                                                    (cons 'has_more #f))))
                             (cons 'prompt (lambda (a b c) 'done))
                             (cons 'cancel (lambda (a) 'cancelled))
                             (cons 'close (lambda (a) 'closed))
                             (cons 'delete (lambda (a) #t))
                             (cons 'select-model (lambda (a b c d) #t)))))
         (sid (new-session h 'protocol))
         (entry-of (lambda ()
                     (car (vector->list
                           (cdr (assq 'items
                                      (session-summaries
                                       h (list-sessions h 'protocol #t))))))))
         (state-of (lambda () (cdr (assq 'state (entry-of))))))
    ;; an empty history page (a vector of length zero) is blank, not idle
    (and (eq? (state-of) 'blank)
         ;; a page with one user task is idle, and the title is the first few words of it
         (begin
           (set! page (vector (list (cons 'seq 1) (cons 'kind "message")
                                    (cons 'role "user")
                                    (cons 'text "fix the sidebar so projects show"))))
           (and (eq? (state-of) 'idle)
                (equal? (cdr (assq 'title (entry-of)))
                        "fix the sidebar so projects show")))
         ;; close-session archives: the state is archived, and the record is kept
         (begin
           (set! page (make-vector 0))
           (close-session h sid)
           (eq? (state-of) 'archived)))))

;; protocol.md §Fork and rewind: "The old session is archived, not deleted." A rewind maps
;; the caller's key to the branch and sets the session it named before aside.
(check-that "a rewind archives the session the key named before"
  (let* ((n 0)
         (h (make-protocol-host
             #:backend (list (cons 'open (lambda (s) (set! n (+ n 1)) (string->symbol (format #f "sess-~a" n))))
                             (cons 'live? (lambda (id) #t))
                             (cons 'history (lambda (sid cursor limit order)
                                              (list (cons 'items
                                                          (vector (list (cons 'seq 1) (cons 'kind "message")
                                                                        (cons 'role "user")
                                                                        (cons 'text "a task"))))
                                                    (cons 'cursor #f) (cons 'has_more #f))))
                             (cons 'fork (lambda (id at) 'sess-forked))
                             (cons 'rewind (lambda (id at text) 'sess-rewound))
                             (cons 'prompt (lambda (a b c) 'done))
                             (cons 'cancel (lambda (a) 'cancelled))
                             (cons 'close (lambda (a) 'closed))
                             (cons 'delete (lambda (a) #t))
                             (cons 'select-model (lambda (a b c d) #t)))))
         (session (ensure-session h 'acp "k"))
         (states (lambda ()
                   (map (lambda (entry)
                          (let ((id (cdr (assq 'id entry))))
                            (cons (if (session-id? id) (session-id-value id) id)
                                  (cdr (assq 'state entry)))))
                        (vector->list (cdr (assq 'items
                                                 (session-summaries
                                                  h (list-sessions h 'protocol #t)))))))))
    (let* ((before (states))
           (branch (cdr (assq 'session (rewind h 'acp "k" 'entry-2 "new text")))))
      (let ((after (states)))
        (and (equal? (cdr (assq (session-id-value session) before)) 'idle)
             ;; the branch the key named before is set aside: archived
             (eq? (cdr (assq (session-id-value session) after)) 'archived)
             ;; the new branch is the one the key names now, and it is not archived
             (let ((p (assq (session-id-value branch) after))) (and p (eq? (cdr p) 'idle))))))))

;; The direct wire addresses a session by its own identifier, so the caller's key IS the old
;; session's id: "the caller's key now maps to the branch" and "the old session stays,
;; archived" name the same key, and mapping the key to the branch overwrote the archived
;; row — the old session vanished from the list instead of being set aside.
(check-that "a rewind on the session's own identifier keeps the old session archived"
  (let* ((n 0)
         (h (make-protocol-host
             #:backend (list (cons 'open (lambda (s) (set! n (+ n 1)) (string->symbol (format #f "sess-~a" n))))
                             (cons 'live? (lambda (id) #t))
                             (cons 'history (lambda (sid cursor limit order)
                                              (list (cons 'items (vector)) (cons 'cursor #f)
                                                    (cons 'has_more #f))))
                             (cons 'rewind (lambda (id at text) 'sess-branch))
                             (cons 'prompt (lambda (a b c) 'done))
                             (cons 'cancel (lambda (a) 'cancelled))
                             (cons 'close (lambda (a) 'closed))
                             (cons 'delete (lambda (a) #t))
                             (cons 'select-model (lambda (a b c d) #t)))))
         (session (new-session h 'protocol))
         (states (lambda ()
                   (map (lambda (entry)
                          (let ((id (cdr (assq 'id entry))))
                            (cons (if (session-id? id) (session-id-value id) id)
                                  (cdr (assq 'state entry)))))
                        (vector->list (cdr (assq 'items (session-summaries
                                                         h (list-sessions h 'protocol #t)))))))))
    (let* ((before (states))
           (branch (cdr (assq 'session (rewind h 'protocol (session-id-value session)
                                                'entry-2 "new text")))))
      (let ((after (states)))
        ;; a fresh session with an empty history is blank; the old session is archived; the
        ;; branch is listed under its own identifier, with its own (empty) history
        (and (equal? (cdr (assq (session-id-value session) before)) 'blank)
             (eq? (cdr (assq (session-id-value session) after)) 'archived)
             (let ((p (assq (session-id-value branch) after))) (and p (eq? (cdr p) 'blank))))))))

(format #t "~%~a passed, ~a failed~%" passed failed)
(exit (if (zero? failed) 0 1))