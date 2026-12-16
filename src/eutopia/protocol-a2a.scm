;;; eutopia-protocol-a2a — A2A translated onto the host's operations.
;;;
;;; Written from docs/reference/a2a.md. A submitted task is ensure-session then prompt; the
;;; agent card is the adapter's own static description, published and nothing else.

(define-module (eutopia protocol-a2a)
  #:use-module (eutopia cordis)
  #:use-module (eutopia protocol-host)
  #:export (component-provides component-version
            make-a2a-adapter a2a-adapter-id a2a-agent-card
            a2a-on-task-submitted a2a-on-cancel protocol-a2a-effect-body
            protocol-a2a-service))

(define (component-provides) '(eutopia-protocol-a2a))
(define (component-version) "0.1.0")

(define (a2a-adapter-id) 'a2a)

(define* (make-a2a-adapter host #:key (card '()))
  "The adapter as the host needs it, with the card it publishes."
  (lambda (operation . args)
    (case operation
      ((id) 'a2a)
      ((card) card)
      ((task-submitted) (apply ensure-session host 'a2a args))
      ((prompt) (apply prompt host args))
      ((cancel) (apply cancel host args))
      ((list) (list-sessions host 'a2a))
      (else (error "protocol-a2a: not an A2A operation" operation)))))

(define (a2a-on-task-submitted adapter task-id text)
  (adapter 'task-submitted task-id text))

(define (a2a-on-cancel adapter session)
  (adapter 'cancel session))

(define (a2a-agent-card adapter)
  "Capability discovery reads the card. The harness's own capabilities are the deployment's."
  (adapter 'card))

(define (protocol-a2a-service adapter)
  "What a consumer of this component may call: the adapter over the host, and its card."
  (list 'service
        (cons 'adapter adapter)
        (cons 'card (lambda () (a2a-agent-card adapter)))
        (cons 'task-submitted (lambda (task-id text) (a2a-on-task-submitted adapter task-id text)))
        (cons 'cancel (lambda (session) (a2a-on-cancel adapter session)))))

(define (protocol-a2a-effect-body ctx config)
  "The effect body: the A2A adapter over the host on the context.

   A2A is a server other agents call, not a client that drives a session: a task is a
   session, reached through the same mapping every other protocol uses."
  (let ((host-service (ctx-ref/unchecked ctx 'eutopia-protocol-host #f)))
    (unless host-service
      (error "protocol-a2a: no protocol host on the context"))
    (let* ((host (let ((p (assq 'host (cdr host-service)))) (and p (cdr p))))
           (adapter (make-a2a-adapter host)))
      (ctx-provide ctx 'eutopia-protocol-a2a (protocol-a2a-service adapter))
      adapter)))
