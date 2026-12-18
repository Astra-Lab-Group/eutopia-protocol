;;; eutopia-protocol-direct — the harness's own wire, served.
;;;
;;; Written from docs/reference/protocol.md. This is the protocol an interface client speaks
;;; directly: its methods are the host's operations under the names the document gives them, so
;;; there is no semantic translation here — only framing. The host owns the mapping, the claims,
;;; the attach table and the session/request round trip (session-ownership.md). What this
;;; module owns is the wire: JSON-RPC over stdio or a socket, one message per line, named
;;; update objects carrying `seq`, and the cursor/limit fields of a history page.

(define-module (eutopia protocol-direct)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:use-module (ice-9 format)
  #:use-module (ice-9 rdelim)
  #:use-module (json)
  #:use-module (eutopia cordis)
  #:use-module (eutopia protocol-host)
  #:export (component-provides component-version
            make-direct-serving
            direct-dispatch direct-serve
            direct-write-update direct-write-request direct-notifier
            protocol-direct-effect-body protocol-direct-service))

(define (component-provides) '(eutopia-protocol-direct))
(define (component-version) "0.1.0")

;;; ---------------------------------------------------------------------------
;;; The wire
;;; ---------------------------------------------------------------------------
;;;
;;; protocol.md §Transport: "JSON-RPC 2.0, one message per line." §Updates: "Every
;;; session/update is a named object, not a positional list, and carries seq, a number that
;;; increases within a session." The host's values are records and lists; `wire` is the one
;;; place the two meet, as it is in protocol-acp.

(define (wire-object alist)
  "An alist as a JSON object: string keys, each value wired."
  (map (lambda (p)
         (cons (if (symbol? (car p)) (symbol->string (car p)) (car p))
               (wire (cdr p))))
       alist))

(define (wire value)
  (cond ((session-id? value) (symbol->string (session-id-value value)))
        ((turn-result? value) (symbol->string (turn-result-state value)))
        ((host-claim-refusal? value)
         ;; session-ownership.md: a refusal is machine-readable — the client branches on
         ;; `session-not-owned`, not on a sentence.
         (list (cons "reason" "session-not-owned")
               (cons "session" (symbol->string (host-claim-refusal-session value)))
               (cons "holder" (symbol->string (host-claim-refusal-holder value)))
               (cons "since" (host-claim-refusal-since value))
               (cons "message" (host-claim-refusal-message value))))
        ((and (pair? value) (not (list? value)))
         (list (cons (wire (car value)) (wire (cdr value)))))
        ;; An alist: pairs whose car is a symbol or a string — a JSON object.
        ((and (list? value) (pair? value)
              (every (lambda (p) (and (pair? p)
                                      (or (symbol? (car p)) (string? (car p)))))
                     value))
         (wire-object value))
        ;; Anything else that is a list is an array.
        ((vector? value) (list->vector (map wire (vector->list value))))
        ((list? value) (list->vector (map wire value)))
        ((symbol? value) (symbol->string value))
        (else value)))

;;; ---------------------------------------------------------------------------
;;; A serving: the connection's identity, its sequence, and what it is attached to
;;; ---------------------------------------------------------------------------
;;;
;;; `seq` is per session and increases within it (protocol.md §Updates). The counter lives here
;;; because it is a property of the stream this connection is writing, not of the session
;;; record.

(define-record-type <serving>
  (make-direct-serving host in out id)
  direct-serving?
  (host serving-host)
  (in serving-in)
  (out serving-out)
  ;; The holder this connection writes under: a fresh name per served connection, so two
  ;; connections are two writers (session-ownership.md).
  (id serving-id)
  (seq serving-seq set-serving-seq!)       ; (session-id . next) pairs
  (attached serving-attached0 set-serving-attached!))  ; the session ids this connection is on

(define (serving-attached serving)
  "The session ids this connection is attached to (() until it attaches)."
  (or (serving-attached0 serving) '()))

(define (seq-table serving)
  "The (session-id . next) table; () until something is written."
  (or (serving-seq serving) '()))

(define (next-seq! serving session-id)
  (let* ((table (seq-table serving))
         (p (assq session-id table))
         (n (and p (cdr p))))
    (if n
        (begin (set-cdr! p (+ n 1)) (+ n 1))
        (begin (set-serving-seq! serving (cons (cons session-id 1) table))
               1))))

(define message-counter 0)
(define (next-message-id!)
  (set! message-counter (+ message-counter 1))
  (string-append "m" (number->string message-counter)))

(define (event-kind event)
  "The event's kind: an alist with an `event` key, or a plain list whose head is the kind."
  (cond ((not (pair? event)) #f)
        ((and (list? event) (every pair? event))
         (let ((p (assq 'event event))) (and p (cdr p))))
        (else (car event))))

(define (event-body event)
  "The event's payload: the cdr of a plain list, or the alist without its `event` key."
  (cond ((and (list? event) (every pair? event))
         (filter (lambda (p) (not (eq? (car p) 'event))) event))
        ((pair? event) (cdr event))
        (else '())))

(define (wire-update serving event message-id)
  "One event as a named object with `seq` (protocol.md §Updates). A text delta is a
`message` with `delta: true` and a `messageId`; anything else is named by its event kind."
  (let* ((kind (event-kind event))
         (body (event-body event))
         (named (cond
                 ((eq? kind 'text)
                  (list (cons "kind" "message")
                        (cons "role" "assistant")
                        (cons "text" (if (pair? body) (car body) ""))
                        (cons "messageId" message-id)
                        (cons "delta" #t)))
                 (else
                  (append (list (cons "kind" (symbol->string (or kind 'event))))
                          (if (and (pair? body) (list? body) (every pair? body))
                              (wire body)
                              (list (cons "value" (wire (if (pair? body)
                                                            (if (pair? (cdr body)) body (car body))
                                                            "")))))))))
         (named (if (assq "seq" named) named (cons (cons "seq" 0) named))))
    named))

;;; ---------------------------------------------------------------------------
;;; Methods
;;; ---------------------------------------------------------------------------
;;;
;;; The method set is protocol.md's. A method's parameters are an object (protocol.md's named
;;; shape), and each name is the host operation the document says it is.

(define (param params name default)
  ;; A JSON object's keys are strings (json-string->scm); a caller may also hand a symbol.
  ;; Either spelling names the same parameter.
  (let ((p (and (list? params)
                (or (assoc name params)
                    (assq (string->symbol name) params)))))
    (if p (cdr p) default)))

(define (lookup host protocol external)
  "The session for an external key: the host's mapping, or `ensure-session` to create it."
  (let ((row (host-mapping host protocol external)))
    (or (and row (mapping-internal row))
        (ensure-session host protocol external))))

(define (direct-dispatch serving method params)
  "One protocol method, as the host operation it names."
  (define host (serving-host serving))
  (define (sid params) (lookup host 'protocol (param params "session" #f)))
  (cond
   ((string=? method "session/new")
    (wire (ensure-session host 'protocol (param params "session" #f))))
   ((string=? method "session/attach")
    (let* ((session (sid params))
           (cursor (param params "cursor" #f))
           (limit (param params "limit" 100))
           (order (param params "order" 'latest)))
      ;; Attaching subscribes this connection and answers one page of the projected history
      ;; with the boundary seq (protocol.md §Attach and history).
      (host-attach! host (session-id-value session) (list (serving-id serving)
                                                         (serving-out serving)))
      (set-serving-attached! serving (cons (session-id-value session) (serving-attached serving)))
      (wire (history host session cursor limit order))))
   ((string=? method "session/history")
    (wire (history host (sid params) (param params "cursor" #f)
                   (param params "limit" 100) (param params "order" 'latest))))
   ((string=? method "session/prompt")
    (let* ((session (sid params))
           (text (param params "text" ""))
           (mode (param params "mode" #f))
           (options (if mode (list (cons 'holder (serving-id serving))
                                   (cons 'mode (if (string? mode) (string->symbol mode) mode)))
                        (list (cons 'holder (serving-id serving))))))
      (wire (prompt host session text options))))
   ((string=? method "session/cancel")
    (wire (cancel host (sid params) (list (cons 'holder (serving-id serving))))))
   ((string=? method "session/close")
    (wire (close-session host (sid params))))
   ((string=? method "session/list")
    (wire (list-sessions host 'protocol #t)))
   ((string=? method "session/models")
    (wire (models host)))
   ((string=? method "session/select-model")
    (wire (select-model host (sid params) (param params "provider" #f)
                        (param params "model" #f) (param params "reasoning" #f))))
   ((string=? method "session/fork")
    (wire (fork host 'protocol (param params "session" #f) (param params "at" #f))))
   ((string=? method "session/rewind")
    (wire (rewind host 'protocol (param params "session" #f) (param params "at" #f)
                  (param params "text" ""))))
   ((string=? method "config/describe")
    (wire (config-describe host)))
   ((string=? method "config/set")
    (wire (config-set host (param params "component" #f)
                      (param params "field" #f) (param params "value" #f))))
   (else (error "protocol-direct: no such method" method))))

;;; ---------------------------------------------------------------------------
;;; Serving one connection
;;; ---------------------------------------------------------------------------
;;;
;;; A connection reads a line, answers it, and stays attached until its input ends — the same
;;; loop a wire serves with. The host's attach table gives us the request round trip: a
;;; request frame this reader sees carrying an id and no method settles a pending request and
;;; is not dispatched as a method (session-ownership.md).

(define connection-counter 0)
(define (fresh-holder)
  "A fresh holder name for one served connection."
  (set! connection-counter (+ connection-counter 1))
  (string-append "direct-" (number->string connection-counter)))

(define (direct-write-request id kind payload connection)
  "The wire frame of one `session/request`, written to CONNECTION's output."
  (let ((out (cadr connection)))
    (display (scm->json-string
              `(("jsonrpc" . "2.0")
                ("id" . ,id)
                ("method" . "session/request")
                ("params" . (("kind" . ,(symbol->string kind))
                             ("request" . ,(scm->json-string (host-wire-payload payload)))))))
             out)
    (newline out)
    (force-output out)))

(define (direct-write-update serving session-id event)
  "One event as a `session/update` notification on this connection's output, with `seq`."
  (let* ((n (next-seq! serving session-id))
         (frame (wire-update serving event (next-message-id!)))
         (frame (cons (cons "seq" n)
                      (filter (lambda (p) (not (equal? (car p) "seq"))) frame))))
    (display (scm->json-string
              `(("jsonrpc" . "2.0")
                ("method" . "session/update")
                ("params" . ,frame)))
             (serving-out serving))
    (newline (serving-out serving))
    (force-output (serving-out serving))))

(define (direct-notifier serving session-id)
  "The writer a deployment's event sink calls for SESSION-ID: one session/update per event.
A notification carries no id: the client does not reply to one."
  (lambda (event)
    (direct-write-update serving session-id event)))

(define (direct-reply serving method params id)
  "The JSON-RPC frame answering one method call: its result, or an error when the host
refused or raised."
  (catch #t
    (lambda ()
      (let ((value (direct-dispatch serving method (or params '()))))
        (if (and (pair? value) (assoc-ref value "reason"))
            (list (cons "jsonrpc" "2.0") (cons "id" id)
                  (cons "error" (list (cons "code" -32001)
                                      (cons "message" (assoc-ref value "message"))
                                      (cons "data" value))))
            (list (cons "jsonrpc" "2.0") (cons "id" id) (cons "result" value)))))
    (lambda (key . args)
      (list (cons "jsonrpc" "2.0") (cons "id" id)
            (cons "error" (list (cons "code" -32603)
                                (cons "message" (format #f "~a: ~a" key args))))))))

(define* (direct-serve serving #:optional (in (current-input-port)) (out (current-output-port)))
  "Serve one direct connection until its input ends."
  (let loop ()
    (let ((line (read-line in)))
      (cond
       ((eof-object? line)
        ;; A connection that ended is no longer attached to anything.
        (for-each (lambda (session-id)
                    (host-detach! (serving-host serving) session-id (serving-id serving)))
                  (serving-attached serving)))
       (else
        (unless (string-null? (string-trim-both line))
          (let* ((request (catch #t
                            (lambda () (json-string->scm line))
                            (lambda (key . args) #f)))
                 (id (and (list? request) (assoc-ref request "id")))
                 (method (and (list? request) (assoc-ref request "method")))
                 (params (and (list? request) (assoc-ref request "params")))
                 (is-answer (and (list? request) id (not method)
                                 (let ((pid (if (string? id) id (number->string id))))
                                   (host-settle! (serving-host serving) pid
                                                 (assoc-ref request "result"))
                                   #t))))
            (unless is-answer
              (let ((reply (direct-reply serving method params id)))
                (display (scm->json-string reply) out)
                (newline out)
                (force-output out)))
            (loop))))
       )))
  #t)

;;; ---------------------------------------------------------------------------
;;; The component
;;; ---------------------------------------------------------------------------

(define (protocol-direct-service host in out)
  "What a consumer of this component may call: the serving over HOST on a connection."
  (let ((serving (make-direct-serving host in out (fresh-holder))))
    (list 'service
          (cons 'serving serving)
          (cons 'serve (lambda () (direct-serve serving in out)))
          (cons 'write-update (lambda (session-id event)
                                (direct-write-update serving session-id event)))
          (cons 'notifier (lambda (session-id) (direct-notifier serving session-id)))
          (cons 'write-request direct-write-request)
          (cons 'in in)
          (cons 'out out))))

(define (protocol-direct-effect-body ctx config)
  "The effect body: the direct wire over the host on the context."
  (let ((host-service (ctx-ref/unchecked ctx 'eutopia-protocol-host #f)))
    (unless host-service
      (error "protocol-direct: no protocol host on the context"))
    (let ((host (let ((p (assq 'host (cdr host-service)))) (and p (cdr p)))))
      (ctx-provide ctx 'eutopia-protocol-direct
                   (protocol-direct-service host (current-input-port) (current-output-port)))
      host)))
