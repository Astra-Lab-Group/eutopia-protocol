;;; eutopia-protocol-acp — ACP translated onto the host's operations.
;;;
;;; Written from docs/reference/acp.md. Translation only: a session start is ensure-session, a
;;; turn is prompt, a cancel is cancel. Nothing here carries a token; a client that wants them
;;; reads the session's own surface.

(define-module (eutopia protocol-acp)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:use-module (ice-9 format)
  #:use-module (ice-9 rdelim)
  #:use-module (ice-9 threads)
  #:use-module (json)
  #:use-module (eutopia cordis)
  #:use-module (eutopia protocol-host)
  #:export (component-provides component-version
            make-acp-adapter acp-adapter-id
            acp-on-session-start acp-on-prompt acp-on-cancel acp-on-close
            acp-dispatch acp-serve acp-notifier
            acp-request
            acp-request-open
            make-acp-hub hub-attach! hub-detach! hub-attached hub-request
            acp-settle-answer
            protocol-acp-effect-body protocol-acp-service
            acp-serve-connection))

(define (component-provides) '(eutopia-protocol-acp))
(define (component-version) "0.5.0")

(define (acp-adapter-id) 'acp)

(define (as-session host key)
  "A key from the wire is an external identifier; the host's operations take a session. A caller
   that already holds one passes it through, so resolving twice cannot create a second session."
  (if (session-id? key) key (ensure-session host 'acp key)))

(define connection-counter 0)
(define (next-connection-id)
  "A fresh holder name for one served connection."
  (set! connection-counter (+ connection-counter 1))
  connection-counter)

(define (make-acp-adapter host . options)
  "The adapter as the host needs it: a procedure of an operation and its arguments, every one
of which is a host operation. What an ACP byte means is this module's to say; what a session
does is not.

   HOLDER names the connection this adapter serves, when one is given: a prompt or a cancel
   is a write on the session, and the host admits one writer per turn (session-ownership.md).
   Two connections served by this process hold two different HOLDER values, so the second is
   refused with the holder named rather than admitted."
  (let* ((named (let ((p (and (pair? options) (assq 'holder (car options)))))
                  (and p (cdr p))))
         ;; One adapter serves one connection. Without a holder named by the deployment, the
         ;; connection itself is the holder — a fresh one per adapter, so two adapters are
         ;; two writers rather than one.
         (holder (or named (string->symbol (format #f "acp-connection-~a" (next-connection-id))))))
    (lambda (operation . args)
      (case operation
        ((id) 'acp)
        ((session-start) (apply ensure-session host 'acp args))
        ((prompt)
         ;; ARGS is (session text) or (session text options): the options the caller sent
         ;; (a `mode`, input-modes.md) are merged with this connection's holder, in one
         ;; alist. The holder always wins a name clash: it is this connection's, not a
         ;; client's to claim.
         (let* ((session (as-session host (car args)))
                (text (cadr args))
                (given (if (and (pair? (cddr args)) (list? (caddr args)))
                           (caddr args)
                           '()))
                (options (cons (cons 'holder holder)
                               (remove (lambda (p) (eq? (car p) 'holder)) given))))
           (prompt host session text options)))
        ((cancel) (cancel host (as-session host (car args))
                          (if holder (list (cons 'holder holder)) '())))
        ((close) (close-session host (as-session host (car args))))
        ((list) (list-sessions host 'acp))
        (else (error "protocol-acp: not an ACP operation" operation))))))

(define (acp-on-session-start adapter key)
  (adapter 'session-start key))

(define (acp-on-prompt adapter session text . rest)
  (if (and (pair? rest) (car rest))
      (adapter 'prompt session text (list (cons 'mode (string->symbol (car rest)))))
      (adapter 'prompt session text)))

(define (acp-on-cancel adapter session)
  (adapter 'cancel session))

(define (acp-on-close adapter session)
  (adapter 'close session))

;;; ---------------------------------------------------------------------------
;;; The wire
;;; ---------------------------------------------------------------------------
;;;
;;; acp.md §The wire: JSON-RPC 2.0 over stdio, one message per line, the method names ACP's
;;; and the mapping total. The reply carries a result or an error and never a token.

;;; The host's values are records; the wire has JSON. This is the only place the two meet.
(define (wire value)
  (cond ((session-id? value) (symbol->string (session-id-value value)))
        ((turn-result? value) (symbol->string (turn-result-state value)))
        ((host-claim-refusal? value)
         ;; A refusal is machine-readable: the client branches on `session-not-owned` rather
         ;; than parsing a sentence (session-ownership.md §The claim, and what a refusal says).
         (list (cons "reason" "session-not-owned")
               (cons "session" (symbol->string (host-claim-refusal-session value)))
               (cons "holder" (symbol->string (host-claim-refusal-holder value)))
               (cons "since" (host-claim-refusal-since value))
               (cons "message" (host-claim-refusal-message value))))
        ;; An event written as a dotted pair — the terminating one is (event . done) — is one key
        ;; and its value, and a dotted pair is not a list: left alone, the JSON writer reads it
        ;; as an alist entry and takes its car, which is a symbol, and the exception escapes
        ;; through the model layer's catch as a transport failure. The pair is the event; the
        ;; shape is this layer's to decide.
        ((and (pair? value) (not (list? value)))
         (list (cons (wire (car value)) (wire (cdr value)))))
        ((and (list? value) (every pair? value))
         (map (lambda (p) (cons (car p) (wire (cdr p)))) value))
        ((list? value) (map wire value))
        ((symbol? value) (symbol->string value))
        (else value)))

(define (acp-dispatch adapter method params)
  "One ACP method, as the host operation the mapping names."
  ;; guile-json parses a JSON array as a vector, so a positional argument arrives in one of two
  ;; shapes. Normalising here rather than in every branch means one place decides.
  (let* ((params (cond ((vector? params) (vector->list params))
                       ((list? params) params)
                       (else '())))
         (key (if (pair? params) (car params) #f))
         (text (if (and (pair? params) (pair? (cdr params))) (cadr params) ""))
         ;; The mode is the third positional when the client sends one (input-modes.md):
         ;; absent means the ordinary `queue`.
         (mode (if (and (pair? params) (pair? (cdr params)) (pair? (cddr params)))
                   (caddr params)
                   #f)))
    (cond
     ((string=? method "session/start") (wire (acp-on-session-start adapter key)))
     ((string=? method "session/prompt") (wire (acp-on-prompt adapter key text mode)))
     ((string=? method "session/cancel") (wire (acp-on-cancel adapter key)))
     ((string=? method "session/close") (wire (acp-on-close adapter key)))
     ((string=? method "session/list") (wire (adapter 'list)))
     (else (error "protocol-acp: no such method" method)))))

;;; ---------------------------------------------------------------------------
;;; session/request — the server asks the client to decide
;;; ---------------------------------------------------------------------------
;;;
;;; protocol.md §Message classes: "`session/request` is a blocking round trip. The server waits
;;; for the client's answer; that session does not advance meanwhile." The ID is the server's:
;;; it allocates one, writes a JSON-RPC request with an id and no method reply, and reads one
;;; line back carrying the same id.

(define (acp-request-open out id kind request)
  "Write a `session/request` and return the id the client must answer.
   KIND names what is being decided (`approval` or `question`); REQUEST is the payload
   the client renders."
  (display (scm->json-string
            `(("jsonrpc" . "2.0")
              ("id" . ,id)
              ("method" . "session/request")
              ("params" . (("kind" . ,(symbol->string kind))
                           ("request" . ,(scm->json-string request))))))
           out)
  (newline out)
  (force-output out)
  id)

(define (acp-request-read in expected-id)
  "Read one answer for REQUEST-ID from IN. Returns the option string the client chose, or
   #f when the line is not an answer to this request."
  (let ((line (read-line in)))
    (cond
     ((eof-object? line) #f)
     (else
      (let ((msg (catch #t (lambda () (json-string->scm line)) (lambda (key . args) #f))))
        (cond
         ((not (list? msg)) #f)
         ((not (equal? (assoc-ref msg "id") expected-id)) #f)
         (else
          (let ((result (assoc-ref msg "result")))
            (cond
             ((string? result) result)
             ((assoc-ref msg "error") #f)
             (else #f))))))))))

(define (acp-request id kind request in out)
  "Send a request and block for its answer (protocol.md §Message classes).
   Returns the client's option string, or #f when the client did not answer this request."
  (acp-request-open out id kind request)
  (acp-request-read in id))

;;; ---------------------------------------------------------------------------
;;; Attached connections, and a request several of them may answer
;;; ---------------------------------------------------------------------------
;;;
;;; session-ownership.md: a `session/request` the host sent to the attached connections may be
;;; answered by any of them that was sent it; a connection that cannot show the request
;;; declines rather than answering; a request every recipient declined, or whose recipients
;;; all disconnected, is settled as unanswered — and it is not re-sent to a connection that
;;; attached later.
;;;
;;; A hub is what one process has attached. `acp-serve` registers its connection on it when it
;;; is given one; the reader of each connection settles answers by id, so asking several
;;; connections at once needs no second reader on any connection's stream.

(define-record-type <acp-hub>
  (%make-acp-hub connections pending next-id mutex)
  acp-hub?
  (connections hub-connections)
  (pending hub-pending)
  (next-id hub-next-id set-hub-next-id!)
  (mutex hub-mutex))

(define-record-type <pending>
  (%make-pending mutex condvar)
  pending?
  (mutex pending-mutex)
  (condvar pending-condvar)
  ;; answer: #f until one arrives; remaining: recipients that have not yet declined
  (answer pending-answer set-pending-answer!)
  (remaining pending-remaining set-pending-remaining!))

(define (make-acp-hub)
  "The connections a process has attached, and the requests waiting for an answer."
  (%make-acp-hub (make-hash-table) (make-hash-table) 0 (make-mutex)))

(define (hub-attach! hub session-id connection)
  "Register CONNECTION as attached to SESSION-ID. A connection is (id writer): WRITER is the
   port its frames are written to and its reader settles answers by id."
  (with-mutex (hub-mutex hub)
    (hash-set! (hub-connections hub) session-id
               (cons connection (or (hash-ref (hub-connections hub) session-id) '())))))

(define (hub-detach! hub session-id connection)
  "A connection that ended is no longer attached."
  (with-mutex (hub-mutex hub)
    (let ((now (remove (lambda (c) (eq? (car c) (car connection)))
                       (or (hash-ref (hub-connections hub) session-id) '()))))
      (if (null? now)
          (hash-remove! (hub-connections hub) session-id)
          (hash-set! (hub-connections hub) session-id now)))))

(define (hub-attached hub session-id)
  "The connections attached to SESSION-ID now."
  (with-mutex (hub-mutex hub)
    (or (hash-ref (hub-connections hub) session-id) '())))

(define (hub-next-request-id! hub)
  (with-mutex (hub-mutex hub)
    (set-hub-next-id! hub (+ 1 (hub-next-id hub)))
    (hub-next-id hub)))

(define (hub-settle! hub id answer)
  "An answer (or a decline, ANSWER = #f) for request ID from one recipient. The first non-#f
   answer wins; when every recipient has declined, the request is settled as unanswered."
  (let ((p (hash-ref (hub-pending hub) id)))
    (when p
      (with-mutex (pending-mutex p)
        (cond
         ((pending-answer p) #t)               ; already answered: this one is late
         (answer (set-pending-answer! p answer))
         (else (set-pending-remaining! p (- (pending-remaining p) 1))))
        (when (or (pending-answer p) (<= (pending-remaining p) 0))
          (signal-condition-variable (pending-condvar p)))
        #t))))

(define (hub-request hub session-id kind payload)
  "Send a `session/request` to every connection attached to SESSION-ID and wait for the first
   answer. Answers #f when every recipient declined or disconnected — the request is not
   re-sent to a connection that attaches later."
  (let* ((recipients (hub-attached hub session-id))
         (id (string-append "srq-" (number->string (hub-next-request-id! hub)))))
    (if (null? recipients)
        #f
        (let ((p (%make-pending (make-mutex) (make-condition-variable))))
          (set-pending-answer! p #f)
          (set-pending-remaining! p (length recipients))
          (hash-set! (hub-pending hub) id p)
          ;; Every recipient is sent the frame: the request is shown on each attached surface
          ;; at once, and whichever answers first settles it.
          (for-each
           (lambda (connection)
             (let ((writer (cadr connection)))
               (display (scm->json-string
                         `(("jsonrpc" . "2.0")
                           ("id" . ,id)
                           ("method" . "session/request")
                           ("params" . (("kind" . ,(symbol->string kind))
                                        ("request" . ,(scm->json-string payload))))))
                        writer)
               (newline writer)
               (force-output writer)))
           recipients)
          (with-mutex (pending-mutex p)
            (let loop ()
              (unless (or (pending-answer p) (<= (pending-remaining p) 0))
                (wait-condition-variable (pending-condvar p) (pending-mutex p))
                (loop))))
          (hash-remove! (hub-pending hub) id)
          (pending-answer p)))))

;;; A message on the wire that carries an id and no method is an answer to a request the
;;; server sent (protocol.md §Message classes). It settles the pending request and is not
;;; dispatched as a method.

(define (acp-settle-answer hub msg)
  "When MSG is an answer to a pending request, settle it and answer #t."
  (let ((id (and (list? msg) (assoc-ref msg "id")))
        (method (and (list? msg) (assoc-ref msg "method"))))
    (and (not method) id
         (let ((p (hash-ref (hub-pending hub) (if (string? id) id (number->string id)))))
           (and p
                (begin (hub-settle! hub (if (string? id) id (number->string id))
                                    (assoc-ref msg "result"))
                       #t))))))

(define (acp-notifier out)
  "The writer a deployment's event sink calls, one notification per event, on OUT.

   The transport owns the connection, so it owns the encoding; the deployment owns the binding,
   because the sink is the harness's and the protocol layer is the harness's client. A
   notification carries no id: the client does not reply to one."
  (lambda (event)
    (display (scm->json-string `(("jsonrpc" . "2.0")
                                 ("method" . "session/update")
                                 ("params" . ,(list->vector (map wire event))))) out)
    (newline out)
    (force-output out)))

(define (acp-reply-frame adapter method params id)
  "The JSON-RPC frame answering one method call: its result, or an error when the host
   refused or raised."
  (catch #t
    (lambda ()
      (let ((value (acp-dispatch adapter method (or params '()))))
        (if (and (pair? value) (assoc-ref value "reason"))
            ;; The refusal is a JSON-RPC error so a client cannot mistake it for a turn
            ;; that ran.
            (list (cons "jsonrpc" "2.0") (cons "id" id)
                  (cons "error" (list (cons "code" -32001)
                                      (cons "message" (assoc-ref value "message"))
                                      (cons "data" value))))
            (list (cons "jsonrpc" "2.0") (cons "id" id) (cons "result" value)))))
    (lambda (key . args)
      (list (cons "jsonrpc" "2.0") (cons "id" id)
            (cons "error" (list (cons "code" -32603)
                                (cons "message" (format #f "~a: ~a" key args))))))))

(define* (acp-serve adapter #:optional (in (current-input-port)) (out (current-output-port))
                         #:key hub)
  "Serve one connection: read a message and answer it, until the input ends.

   What the surface produced does not arrive here. A deployment binds its sink to
   `acp-notifier` on this connection's output, so notifications are written while the method
   that produced them still runs, by the one writer the connection has.

   HUB, when given, is what this connection attaches to. A session start registers this
   connection on it, so a request the server sends reaches every attached connection; a frame
   this reader sees carrying an id and no method settles a pending request and is not
   dispatched as a method. Attaching is not writing — session-ownership.md."
  (define cid (next-connection-id))
  (define (answer? request)
    (and hub (list? request) (assoc-ref request "id")
         (not (assoc-ref request "method"))
         (acp-settle-answer hub request)))
  (define (attach! method params)
    ;; A session start attaches this connection to the session it names.
    (when (and hub method (string=? method "session/start"))
      (let ((sid (catch #t
                   (lambda () (acp-dispatch adapter method (or params '())))
                   (lambda (k . a) #f))))
        (and sid (session-id? sid)
             (begin (hub-attach! hub (session-id-value sid) (list cid out))
                    (session-id-value sid))))))
  (let loop ((attached #f))
    (let ((line (read-line in)))
      (cond
       ((eof-object? line)
        (when (and hub attached) (hub-detach! hub attached (list cid out))))
       (else
        (unless (string-null? (string-trim-both line))
          (let* ((request (catch #t
                            (lambda () (json-string->scm line))
                            (lambda (key . args) #f)))
                 (id (and (list? request) (assoc-ref request "id")))
                 (method (and (list? request) (assoc-ref request "method")))
                 (params (and (list? request) (assoc-ref request "params"))))
            (unless (answer? request)
              (let ((reply (acp-reply-frame adapter method params id)))
                (display (scm->json-string reply) out)
                (newline out)
                (force-output out))
              (let ((sid (attach! method params)))
                (loop (or sid attached))))))
        (loop attached))))))

(define (protocol-acp-service adapter in out)
  "What a consumer of this component may call: the adapter over the host, the connection it
   serves, and the notifier a deployment binds its event sink to.

   The notifier is the writer this connection owns: a deployment binds its sink to it around
   the run, so a notification is written by the one writer the connection has. Exposing it
   here is what lets a deployment serve the surface without knowing the transport's shape."
  (list 'service
        (cons 'adapter adapter)
        (cons 'serve (lambda () (acp-serve adapter in out)))
        (cons 'notifier (lambda () (acp-notifier out)))
        (cons 'in in)
        (cons 'out out)))

(define (protocol-acp-effect-body ctx config)
  "The effect body: the ACP adapter over the host on the context.

   The host is read from the context — the protocol host component provides it there — so
   this component does not build a host of its own."
  (let ((host-service (ctx-ref/unchecked ctx 'eutopia-protocol-host #f)))
    (unless host-service
      (error "protocol-acp: no protocol host on the context"))
    (let* ((host (let ((p (assq 'host (cdr host-service)))) (and p (cdr p))))
           (adapter (make-acp-adapter host))
           (in (current-input-port))
           (out (current-output-port)))
      (ctx-provide ctx 'eutopia-protocol-acp (protocol-acp-service adapter in out))
      adapter)))

(define (acp-serve-connection adapter)
  "Serve one connection with ADAPTER on the current ports."
  (acp-serve adapter))
