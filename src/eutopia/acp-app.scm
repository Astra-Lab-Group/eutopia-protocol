;;; eutopia-acp-app — the bundle an ACP deployment assembles.
;;;
;;; Written from docs/reference/acp-app.md. It declares the host, the adapter, the access row
;;; and the surface rows; what the instance is called, what role it holds and which model it
;;; uses are the deployment's own facts and live elsewhere.

(define-module (eutopia acp-app)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:export (component-provides component-version
            acp-app-bundle bundle-rows bundle-without assemble-bundle!
            make-instance instance? instance-role instance-bundle))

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
