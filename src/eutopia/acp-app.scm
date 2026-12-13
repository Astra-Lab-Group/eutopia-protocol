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
  #:export (component-provides component-version
            acp-app-bundle bundle-rows bundle-without assemble-bundle!
            make-instance instance? instance-role instance-bundle
            make-run-backend acp-app-serve))

(define (component-provides) '(eutopia-acp-app))
(define (component-version) "0.1.0")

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
;; protocol-host.md: the host is a client of a session backend and never reads the session store.
;; This backend's session is one run: the procedure `boot` returns, which answers one task and
;; carries the record itself. Nothing here knows what a harness is, so this module does not import
;; one; a deployment supplies the run, and its binding of the event sink, if it has one.

(define* (make-run-backend run)
  "A backend whose session is one run of RUN, a procedure of one task.

   `open` mints an identifier and holds the run against it; `prompt` runs it and reports the
   conclusion; a session that has answered is finished, so a second prompt on it is refused rather
   than answered with something the record never held."
  (let ((sessions '()) (n 0))
    (define (fresh-id)
      (set! n (+ n 1))
      (string->symbol (string-append "run-" (number->string n))))
    (define (forget id)
      (set! sessions (filter (lambda (e) (not (eq? (car e) id))) sessions)))
    (list
     (cons 'open (lambda (selection)
                   (let ((id (fresh-id)))
                     (set! sessions (cons (cons id 'ready) sessions))
                     id)))
     (cons 'live? (lambda (id) (and (assq id sessions) #t)))
     (cons 'prompt
           (lambda (id text options)
             (let ((entry (assq id sessions)))
               (cond ((not entry) 'closed)
                     ((eq? (cdr entry) 'done) 'closed)
                     (else
                      (let ((answer (run text)))
                        (set! sessions (cons (cons id 'done)
                                             (filter (lambda (e) (not (eq? (car e) id))) sessions)))
                        ;; A conclusion is the loop's: what it reports, this backend reports.
                        (if (and (pair? answer) (eq? (car answer) 'failed)) 'failed 'done)))))))
     ;; A run is synchronous: a cancel would have to arrive while prompt is holding the thread, so
     ;; nothing is cancelled here. Reporting a cancel that did nothing would be a lie in the record.
     (cons 'cancel (lambda (id) 'unchanged))
     (cons 'close (lambda (id) (forget id) 'closed))
     (cons 'delete (lambda (id) (forget id) #t))
     ;; The run's model is the deployment's configuration, not something a protocol client selects.
     (cons 'select-model (lambda (id provider model reasoning) #f)))))

(define* (acp-app-serve run #:key (in (current-input-port)) (out (current-output-port))
                        (bind-events #f))
  "Serve one ACP connection over RUN.

   BIND-EVENTS, when given, is called with a thunk and must call it inside whatever binding makes
   a run's events reach this connection — a deployment that shows text as it arrives passes the
   binding here, so this module stays ignorant of the harness and the harness stays ignorant of
   the wire."
  (let* ((host (make-protocol-host #:backend (make-run-backend run)))
         (serve (lambda () (acp-serve (make-acp-adapter host) in out))))
    (if bind-events (bind-events serve) (serve))))
