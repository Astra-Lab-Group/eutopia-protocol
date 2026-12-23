;; Everything a contributor needs, and everything CI needs. No network at build time.
;;
;;   guix shell -D -f guix.scm -- make check

(use-modules (gnu packages base)
             (gnu packages bash)
             (gnu packages guile)
             (gnu packages virtualization)
             (gnu packages guile-xyz)
             (gnu packages python)
             (gnu packages python-xyz)
             (guix build-system trivial)
             (guix gexp)
             (guix packages))

(package
  (name "eutopia-protocol-dev")
  (version "0")
  (source #f)
  (build-system trivial-build-system)
  (arguments
   (list #:builder #~(mkdir-p (string-append #$output "/share"))))
  (inputs (list gnu-make
                bash-minimal
                bubblewrap
                guile-3.0
                guile-json-4
                python
                python-mkdocs
                python-mkdocs-material
                python-pymdown-extensions))
  (synopsis "Development environment for eutopia-protocol")
  (description
   "Guile, and the Python interpreter and site toolchain the document checks use. The
components' own dependencies arrive when the components do.")
  (home-page "https://example.invalid")
  (license #f))
