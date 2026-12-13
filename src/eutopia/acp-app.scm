;;; eutopia-acp-app — the bundle an ACP deployment assembles.
;;;
;;; Written from docs/reference/acp-app.md. It declares the host, the adapter, the access row
;;; and the surface rows; what the instance is called, what role it holds and which model it
;;; uses are the deployment's own facts and live elsewhere.

(define-module (eutopia acp-app)
  #:use-module (srfi srfi-1)
  #:export (component-provides component-version acp-app-bundle bundle-rows))

(define (component-provides) '(eutopia-acp-app))
(define (component-version) "0.1.0")

(define (acp-app-bundle)
  "The rows, by the names the document uses for them."
  (list 'protocol-host 'protocol-acp 'access 'surface))

(define (bundle-rows bundle)
  "A bundle's rows. Reading one does not depend on which bundle it is."
  bundle)
