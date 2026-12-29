;;; eutopia base64 — the wire's encoding of binary bytes in XML text.
;;;
;;; Guile has no base64 in its standard library; a message can carry only text, and a
;;; chunk's data is text. Standard base64 (RFC 4648), padding included.

(define-module (eutopia base64)
  #:use-module (srfi srfi-1)
  #:export (base64-encode base64-decode))

(define *alphabet*
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")

(define (base64-encode bytes)
  "Encode BYTES (a string) as base64 text."
  (let* ((n (string-length bytes))
         (out (open-output-string)))
    (let loop ((i 0))
      (when (< i n)
        (let* ((b0 (char->integer (string-ref bytes i)))
               (b1 (and (< (+ i 1) n) (char->integer (string-ref bytes (+ i 1)))))
               (b2 (and (< (+ i 2) n) (char->integer (string-ref bytes (+ i 2))))))
          (display (string-ref *alphabet* (ash b0 -2)) out)
          (display (string-ref *alphabet*
                               (+ (ash (logand b0 3) 4)
                                  (if b1 (ash b1 -4) 0)))
                   out)
          (if b1
              (display (string-ref *alphabet*
                                   (+ (ash (logand b1 15) 2)
                                      (if b2 (ash b2 -6) 0)))
                       out)
              (display #\= out))
          (if b2
              (display (string-ref *alphabet* (logand b2 63)) out)
              (display #\= out))
          (loop (+ i 3)))))
    (get-output-string out)))

(define (b64-value c)
  "The six-bit value of a base64 character, or #f for padding."
  (cond ((char=? c #\=) #f)
        ((and (char>=? c #\A) (char<=? c #\Z)) (- (char->integer c) 65))
        ((and (char>=? c #\a) (char<=? c #\z)) (+ 26 (- (char->integer c) 97)))
        ((and (char>=? c #\0) (char<=? c #\9)) (+ 52 (- (char->integer c) 48)))
        ((char=? c #\+) 62)
        ((char=? c #\/) 63)
        (else #f)))

(define (base64-decode text)
  "Decode base64 TEXT back to bytes (a string)."
  (let* ((clean (list->string (filter (lambda (c) (not (char-whitespace? c)))
                                      (string->list text))))
         (n (string-length clean))
         (out (open-output-string)))
    (let loop ((i 0))
      (when (< i n)
        (let* ((v0 (b64-value (string-ref clean i)))
               (v1 (and (< (+ i 1) n) (b64-value (string-ref clean (+ i 1)))))
               (v2 (and (< (+ i 2) n) (b64-value (string-ref clean (+ i 2)))))
               (v3 (and (< (+ i 3) n) (b64-value (string-ref clean (+ i 3))))))
          (when v0
            (display (integer->char (logior (ash v0 2) (ash (or v1 0) -4))) out)
            (when v2
              (display (integer->char
                        (logior (ash (logand (or v1 0) 15) 4) (ash v2 -2)))
                       out))
            (when v3
              (display (integer->char
                        (logior (ash (logand v2 3) 6) v3))
                       out)))
          (loop (+ i 4)))))
    (get-output-string out)))
