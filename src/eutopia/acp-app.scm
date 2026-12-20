;;; eutopia-acp-app — the bundle an ACP deployment assembles.
;;;
;;; Written from docs/reference/acp-app.md. It declares the host, the adapter, the access row
;;; and the surface rows; what the instance is called, what role it holds and which model it
;;; uses are the deployment's own facts and live elsewhere.

(define-module (eutopia acp-app)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:use-module (eutopia protocol-host)
  #:use-module (eutopia protocol-acp)
  #:export (acp-app-bundle bundle-rows bundle-without assemble-bundle!
            make-instance instance? instance-role instance-bundle
            make-session-backend acp-app-serve))

(define (acp-app-bundle)
  "The rows, by the names the document uses for them."
  (list 'protocol-host 'protocol-acp 'access 'surface))

(define (bundle-rows bundle)
  "A bundle's rows. Reading one does not depend on which bundle it is."
  bundle)

(define (bundle-without bundle row)
  "BUNDLE with ROW removed."
  (remove (lambda (r) (eq? r row)) bundle))

(define (assemble-bundle! bundle)
  "An assembled instance, or a refusal. A reachable deployment answers the question of who may
reach it, so a bundle without the access row cannot produce one."
  (unless (memq 'access bundle)
    (error "acp-app: a bundle without the access row does not assemble"))
  (list 'assembled bundle))

;;; "A role belongs to the instance, not to the bundle." Two instances made from one bundle
;;; carry different roles, and neither changes the bundle.
(define-record-type <instance>
  (%make-instance bundle role)
  instance?
  (bundle instance-bundle)
  (role instance-role))

(define* (make-instance #:key bundle role)
  (%make-instance bundle role))

;; ---------------------------------------------------------------------------
;; The process an ACP client starts
;; ---------------------------------------------------------------------------
;;
;; protocol-host.md: the host is a client of a session backend and never reads the session
;; store. The backend is the harness's session surface: it opens a session, answers a prompt
;; on it, and closes it. A SESSIONS value is that surface — whatever provides (open),
;; (prompt session text), (live? session), (close session); a deployment supplies it, and
;; this module knows nothing about what a harness is.
;;
;; A session answers as many prompts as it is given. A prompt joins the session's own record,
;; so the second prompt continues the conversation the first one began.

(define* (make-session-backend sessions)
  "A backend over SESSIONS: a value providing (open), (prompt session text), (live? session)
   and (close session).

   `open` mints an identifier and binds the session to it; `prompt` runs a turn on that
   session and reports what the loop concluded; a session that has been closed is refused."
  (let ((open (cdr (assq 'open sessions)))
        (prompt (cdr (assq 'prompt sessions)))
        (live (cdr (assq 'live? sessions)))
        (close (cdr (assq 'close sessions)))
        (cells '()) (n 0))
    (define (fresh-id)
      ;; protocol.md §Transport: an id is a UTC date, an underscore, sixteen hex digits.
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
                        ;; A conclusion is the loop's: what it reports, this backend reports.
                        (if (and (pair? answer) (eq? (car answer) 'failed)) 'failed 'done)))))))
     ;; A turn is synchronous: a cancel would have to arrive while prompt holds the thread.
     (cons 'cancel (lambda (id) 'unchanged))
     (cons 'close (lambda (id)
                    (let ((entry (assq id cells)))
                      (when entry (close (cdr entry)) (forget id)))
                    'closed))
     (cons 'delete (lambda (id) (forget id) #t))
     ;; The session's model is the deployment's configuration, not something a client selects.
     (cons 'select-model (lambda (id provider model reasoning) #f)))))

(define* (acp-app-serve sessions #:key (in (current-input-port)) (out (current-output-port))
                        (bind-events #f))
  "Serve one ACP connection over SESSIONS.

   BIND-EVENTS, when given, is called with a thunk and must call it inside whatever binding makes
   a session's events reach this connection — a deployment that shows text as it arrives passes
   the binding here, so this module stays ignorant of the harness and the harness stays ignorant
   of the wire."
  (let* ((host (make-protocol-host #:backend (make-session-backend sessions)))
         (serve (lambda () (acp-serve (make-acp-adapter host) in out))))
    (if bind-events (bind-events serve) (serve))))
