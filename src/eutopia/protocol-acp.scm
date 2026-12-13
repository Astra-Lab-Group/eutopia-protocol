;;; eutopia-protocol-acp — ACP translated onto the host's operations.
;;;
;;; Written from docs/reference/acp.md. Translation only: a session start is ensure-session, a
;;; turn is prompt, a cancel is cancel. Nothing here carries a token; a client that wants them
;;; reads the session's own surface.

(define-module (eutopia protocol-acp)
  #:use-module (eutopia protocol-host)
  #:export (component-provides component-version
            make-acp-adapter acp-adapter-id
            acp-on-session-start acp-on-prompt acp-on-cancel acp-on-close
            protocol-acp-effect-body))

(define (component-provides) '(eutopia-protocol-acp))
(define (component-version) "0.1.0")

(define (acp-adapter-id) 'acp)

(define (make-acp-adapter host)
  "The adapter as the host needs it: a procedure of an operation and its arguments, every one
of which is a host operation. What an ACP byte means is this module's to say; what a session
does is not."
  (lambda (operation . args)
    (case operation
      ((id) 'acp)
      ((session-start) (apply ensure-session host 'acp args))
      ((prompt) (apply prompt host args))
      ((cancel) (apply cancel host args))
      ((close) (apply close-session host args))
      ((list) (list-sessions host 'acp))
      (else (error "protocol-acp: not an ACP operation" operation)))))

(define (acp-on-session-start adapter key)
  (adapter 'session-start key))

(define (acp-on-prompt adapter session text)
  (adapter 'prompt session text))

(define (acp-on-cancel adapter session)
  (adapter 'cancel session))

(define (acp-on-close adapter session)
  (adapter 'close session))

(define (protocol-acp-effect-body ctx config)
  (error "protocol-acp: the effect body needs the host it translates onto"))
