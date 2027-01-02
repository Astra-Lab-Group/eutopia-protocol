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
  #:use-module (srfi srfi-19)
  #:use-module (ice-9 format)
  #:use-module (ice-9 rdelim)
  #:use-module (ice-9 textual-ports)
  #:use-module (ice-9 threads)
  #:use-module (sxml simple)
  #:use-module (eutopia cordis)
  #:use-module (eutopia protocol-host)
  #:use-module (eutopia base64)
  #:export (component-provides component-version
            make-direct-serving
            direct-dispatch direct-serve
            direct-write-update direct-write-request direct-notifier
            direct-write-capability-refresh
            new-id id-valid? session-summaries
            session-issue! session-resume session-revoke!
            protocol-direct-effect-body protocol-direct-service))

(define (component-provides) '(eutopia-protocol-direct))
(define (component-version) "0.3.1")

;;; ---------------------------------------------------------------------------
;;; The wire
;;; ---------------------------------------------------------------------------
;;;
;;; protocol.md §Transport: a message is one XML document; the method's name is its element,
;;; `id` the only attribute, every parameter and result field a child element (kebab-case).
;;; A nested value is elements too: an object is elements named by its keys, a list is
;;; repeated <item> elements, a scalar is its text.
;;;
;;; The document declares the vocabulary's namespace on its root; xml->sxml prefixes every
;;; element name with the URI, so the reader strips it and the writer adds it.

(define *namespace* "https://eutopia.harness/ui-protocol/v0.0.1")

(define (kebab name)
  "A field name as the element name the document writes: camelCase to kebab-case."
  (let* ((s (if (symbol? name) (symbol->string name) name))
         (out '()))
    (string-for-each
     (lambda (c)
       (if (char-upper-case? c)
           (set! out (cons (char-downcase c) (cons #\- out)))
           (set! out (cons c out))))
     s)
    (list->string (reverse out))))

(define (wire-value value)
  "A host scalar as the wire writes it: text, a number as its digits, a boolean as true/false.

   A number that is not exact — a rational, an inexact real — is written as its decimal
   approximation rather than in the reader's own spelling: `1/50000` is a fraction, and a
   client reading the wire's digits for a number would parse it as nothing at all."
  (cond ((string? value) value)
        ((and (number? value) (exact? value) (integer? value)) (number->string value))
        ((number? value) (number->string (exact->inexact value)))
        ((boolean? value) (if value "true" "false"))
        (else value)))

(define (wire-object alist)
  "An alist as elements: each key an element named in kebab-case, its value its content.
   A field may be a dotted pair (key . value) or a list (key value); the value is the one
   child either way."
  (map (lambda (p)
         (list (string->symbol (kebab (car p)))
               (wire (if (and (pair? (cdr p)) (null? (cddr p)))
                         (cadr p)
                         (cdr p)))))
       alist))

(define (service-ref service key)
  "The operation KEY of SERVICE. A service is a list whose car is 'service and whose cdr
   is an alist of (key . procedure)."
  (let ((p (assq key (cdr service))))
    (if p (cdr p) (error "service has no operation" key))))

(define (wire value)
  "HOST VALUE as SXML content, per protocol.md §Transport."
  (cond ((session-id? value) (symbol->string (session-id-value value)))
        ((turn-result? value) (symbol->string (turn-result-state value)))
        ((host-claim-refusal? value)
         ;; session-ownership.md: a refusal is machine-readable — the client branches on
         ;; the reason in `data`, not on a sentence. The code is `aborted`.
         (list (list 'reason "session-not-owned")
               (list 'session (symbol->string (host-claim-refusal-session value)))
               (list 'holder (format #f "~a" (host-claim-refusal-holder value)))
               (list 'since (wire-value (host-claim-refusal-since value)))
               (list 'message (host-claim-refusal-message value))))
        ((and (pair? value) (not (list? value)))
         (list (list (wire-value (car value)) (wire-value (cdr value)))))
        ;; An alist: pairs whose car is a symbol or a string.
        ((and (list? value) (pair? value)
              (every (lambda (p) (and (pair? p)
                                      (or (symbol? (car p)) (string? (car p)))))
                     value))
         (wire-object value))
        ((vector? value) (map (lambda (v) (list 'item (wire v))) (vector->list value)))
        ((list? value) (map (lambda (v) (list 'item (wire v))) value))
        ((symbol? value) (symbol->string value))
        (else (wire-value value))))

(define (sxml->text sxml)
  "SXML as the XML text the wire writes, one complete document."
  (let ((out (open-output-string)))
    (sxml->xml sxml out)
    (get-output-string out)))

(define (strip-namespace sxml)
  "Strip this vocabulary's namespace prefix from every element name xml->sxml produced.
   The prefix is the URI followed by a colon; an element with no prefix is left alone."
  (define (strip-name n)
    (if (symbol? n)
        (let* ((s (symbol->string n))
               (pre (string-append *namespace* ":")))
          (if (string-prefix? pre s)
              (string->symbol (substring s (string-length pre)))
              n))
        n))
  (define (walk x)
    (cond ((not (pair? x)) x)
          ((eq? (car x) '@) x)
          (else (cons (strip-name (car x)) (map walk (cdr x))))))
  (map walk (if (and (pair? sxml) (eq? (car sxml) '*TOP*)) (cdr sxml) (list sxml))))

(define (read-document port)
  "One complete document from PORT as a stripped SXML element, or #eof.
   xml->sxml stops at the root element's close, so a stream of documents reads one at a time.
   An empty input is #eof, not a parser error."
  (if (eof-object? (lookahead-char port))
      the-eof-object
      (let ((doc (xml->sxml port #:trim-whitespace? #t)))
        (if (eof-object? doc)
            doc
            (car (strip-namespace doc))))))

;;; ---------------------------------------------------------------------------
;;; A serving: the connection's identity, its sequence, and what it is attached to
;;; ---------------------------------------------------------------------------
;;;
;;; `seq` is per session and increases within it (protocol.md §Updates). The counter lives here
;;; because it is a property of the stream this connection is writing, not of the session
;;; record.

(define-record-type <serving>
  (make-direct-serving host in out id attachments message-id write-lock reqids-lock)
  direct-serving?
  (host serving-host)
  (attachments serving-attachments)
  (in serving-in)
  (out serving-out)
  ;; The holder this connection writes under: a fresh name per served connection, so two
  ;; connections are two writers (session-ownership.md).
  (id serving-id)
  (seq serving-seq set-serving-seq!)       ; (session-id . next) pairs
  (attached serving-attached0 set-serving-attached!)   ; the session ids this connection is on
  (greeted serving-greeted0 set-serving-greeted!)      ; has a hello been answered?
  ;; The message id of the text delta being streamed: the pieces of one message share it
  ;; (protocol.md §Updates: "the pieces of one message share a message-id"), and a `done`
  ;; event ends the message, so the next text delta starts a new one.
  (message-id serving-message-id set-serving-message-id!)
  ;; protocol.md §Transport: one writer per connection - replies and notifications go on
  ;; the same stream, in the order produced, and two threads writing would interleave
  ;; partial documents. A method runs on its own thread now, so every write takes this.
  (write-lock serving-write-lock)
  (reqids serving-reqids0 set-serving-reqids!)
  (disconnected serving-disconnected? set-serving-disconnected!)
  (login serving-login set-serving-login!)
  (authorise serving-authorise set-serving-authorise!)
  (reqids-lock serving-reqids-lock))

(define (serving-greeted? serving) (and (serving-greeted0 serving) #t))

(define (serving-write! serving thunk)
  "Run THUNK under the recursive write lock."
  (with-mutex (serving-write-lock serving)
    (unless (serving-disconnected? serving) (thunk))))

(define (serving-message-id-for! serving event)
  "The message id a text delta EVENT belongs to: the message it is already streaming, or a
   fresh one. A non-text event that ends the turn (`done`) clears it."
  (let ((kind (event-kind event)))
    (cond
     ((eq? kind 'text)
      (or (serving-message-id serving)
          (let ((id (next-message-id!)))
            (set-serving-message-id! serving id)
            id)))
     ((memq kind '(done tool-call)) (set-serving-message-id! serving #f) #f)
     (else #f))))

(define (serving-attached serving)
  "The session ids this connection is attached to (() until it attaches)."
  (or (serving-attached0 serving) '()))

(define (seq-table serving)
  "The (session-id . next) table; () until something is written."
  (or (serving-seq serving) '()))

(define (next-seq! serving session-id)
  (let* ((table (seq-table serving))
         (p (assoc session-id table))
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
  "One event as the children of a `session-update` element (protocol.md §Updates).
   A text delta is a `message` with `delta` true and a `message-id`; anything else is
   named by its event kind."
  (let* ((kind (event-kind event))
         (body (event-body event))
         (named (cond
                 ((eq? kind 'text)
                  (list (list 'kind "message")
                        (list 'role "assistant")
                        (list 'text (if (pair? body) (car body) ""))
                        (list 'message-id message-id)
                        (list 'delta "true")))
                 (else
                  (append (list (list 'kind (symbol->string (or kind 'event))))
                          (if (and (pair? body) (list? body) (every pair? body))
                              (wire body)
                              (list (list 'value (wire (if (pair? body)
                                                            (if (pair? (cdr body)) body (car body))
                                                            "")))))))))
         (named (if (assq 'seq named) named (cons (list 'seq 0) named))))
    named))

;;; ---------------------------------------------------------------------------
;;; Methods
;;; ---------------------------------------------------------------------------
;;;
;;; The method set is protocol.md's. A method's parameters are an object (protocol.md's named
;;; shape), and each name is the host operation the document says it is.

(define (param params name default)
  ;; A message's parameter is a child element: (name value). NAME is the element name
  ;; the document writes, kebab-case; a caller may also hand the CamelCase spelling.
  ;; The value is the element's single child (a string), or its children as a list.
  (let* ((sym (string->symbol (kebab name)))
         (p (and (list? params)
                 (or (assq sym params)
                     (assoc name params)))))
    (cond ((not p) default)
          ((and (pair? (cdr p)) (null? (cddr p))) (cadr p))
          (else (cdr p)))))

(define (element-value element)
  (if (and (pair? (cdr element)) (null? (cddr element)))
      (cadr element)
      (cdr element)))

(define (attachment-ref-values params)
  "Decode `<attachments><item>...</item></attachments>` into ordinary reference alists.
   `param` intentionally unwraps a single child, so normalise the one-item and many-item
   shapes here before the host receives them."
  (let ((raw (param params "attachments" #f)))
    (cond
     ((not raw) '())
     ((and (pair? raw) (eq? (car raw) 'item))
      (list (map (lambda (field) (cons (car field) (element-value field))) (cdr raw))))
     ((list? raw)
      (map (lambda (item)
             (if (and (pair? item) (eq? (car item) 'item))
                 (map (lambda (field) (cons (car field) (element-value field))) (cdr item))
                 item))
           raw))
     (else '()))))

(define (lookup host protocol external)
  "The session for an external key: the host's mapping, or `ensure-session` to create it."
  (let ((row (host-mapping host protocol external)))
    (or (and row (mapping-internal row))
        (ensure-session host protocol external))))

(define (session-by-own-id host protocol key)
  "The session the protocol's own identifier KEY names, or #f. session-new answers that
   identifier (protocol.md §Session: it allocates a session identifier), and every later
   call names the session by it — not by a caller-chosen external key."
  (and (string? key)
       (let ((hit (find (lambda (row)
                          (let ((internal (assq 'internal row)))
                            (and internal
                                 (let ((sid (cdr internal)))
                                   (and (session-id? sid)
                                        (equal? (string->symbol key) (session-id-value sid)))))))
                        (list-sessions host protocol #t))))
         (and hit (cdr (assq 'internal hit))))))

(define (resolve-session host protocol key)
  "The session a <session> value names: its own identifier first, an external key after."
  (or (session-by-own-id host protocol key)
      (lookup host protocol key)))

;;; protocol.md (Session list): session-list answers { items, cursor, has_more }, each item
;;; { id, state, lastActivity, title }. The host lists mapping rows (internal, created,
;;; activity) — the mapping being listed, not the session — so this is where a row becomes
;;; the protocol's own summary. protocol.md §Session list: a state is `blank` (no content
;;; yet), `running`, `idle`, or `archived` (set aside / not live).

(define (history-items-empty? items)
  "Whether a history page's ITEMS carry no entry. ITEMS is a vector (protocol-host.scm:
a list of objects is written as an array only when it is a vector), and a list is the
empty page's other spelling — the check reads both, not just a pair."
  (cond ((not items) #t)
        ((vector? items) (zero? (vector-length items)))
        ((list? items) (null? items))
        (else #f)))

(define (session-state-of host sid)
  "The protocol state of SESSION-ID: archived when it was set aside (the mapping's archived
   flag, written by session-close), running while a turn holds it, blank when its history is
   empty, idle otherwise."
  (let* ((key (if (session-id? sid) (session-id-value sid) sid))
         ;; protocol.md §Session list: archived is the set-aside state, written by
         ;; session-close on the session's mapping row. It is a fact about the list, not a
         ;; probe of whether the record is still loadable: a closed session's record stays
         ;; on disk (protocol.md §Session: Close), so "is it live" would say yes again the
         ;; moment anything resumed it.
         (archived (let ((row (catch #t
                                 (lambda () (find (lambda (r)
                                                    (let ((i (assq 'internal r)))
                                                      (and i (session-id? (cdr i))
                                                           (equal? (session-id-value (cdr i)) key))))
                                                  (list-sessions host 'protocol #t)))
                                 (lambda (k . a) #f))))
                     (and row (let ((p (assq 'archived row))) (and p (cdr p) #t)))))
         (held (catch #t (lambda () (host-claim-of host key)) (lambda (k . a) #f))))
    (cond
     (archived 'archived)
     (held 'running)
     (else
      (let* ((page (catch #t (lambda () (history host sid #f 1 'latest))
                          (lambda (k . a) #f)))
             (items (and page (let ((p (assq 'items page))) (if p (cdr p) '())))))
        (if (history-items-empty? items) 'blank 'idle))))))

(define (first-task-words host sid)
  "The first few words of SID's first task, or \"\" when its history holds no task yet
(protocol.md §Session list: a title starts derived from the first task)."
  (catch #t
    (lambda ()
      (let* ((page (history host sid #f 50 'oldest))
             (items (let ((p (and page (assq 'items page)))) (if p (cdr p) (vector))))
             (texts (map (lambda (item)
                           (let ((kind (assq-ref item 'kind))
                                 (role (assq-ref item 'role))
                                 (text (assq-ref item 'text)))
                             (and (equal? kind "message") (equal? role "user")
                                  (string? text) text)))
                         (vector->list items)))
             (first (find (lambda (t) (and t (not (string-null? (string-trim-both t))))) texts)))
        (if first
            (let* ((words (string-tokenize first))
                   (head (take words (min 8 (length words)))))
              (string-join head " "))
            "")))
    (lambda (k . a) "")))

(define (session-summaries host rows)
  "The host's mapping rows as one session-list page: { items, cursor, has_more }."
  (let ((items (map (lambda (row)
                      (let* ((sid (cdr (assq 'internal row)))
                             (activity (cdr (assq 'activity row)))
                             ;; protocol.md §Session list: the project the session belongs to,
                             ;; or absent when it belongs to none. `project` is a field the row
                             ;; carries; a row that carries none says so by leaving it out.
                             (project (cdr (assq 'project row)))
                             ;; protocol.md §Session list: the model in force for the
                             ;; session, or absent when the session has made no choice and
                             ;; the deployment's default is in force.
                             (selection (cdr (assq 'selection row))))
                        (append
                         (list (cons 'id sid)
                               (cons 'state (session-state-of host sid))
                               (cons 'lastActivity activity)
                               (cons 'title (first-task-words host sid)))
                         (if project
                             (list (cons 'project (project-row-of host project)))
                             '())
                         (if selection
                             (list (cons 'model selection))
                             '()))))
                    rows)))
    ;; guile-json writes a list as an object and a vector as an array (an array is a
    ;; vector on the way out, protocol-host.scm): a list of summaries is a vector here so
    ;; the wire writes repeated <item> elements under <items>.
    (list (cons 'items (list->vector items))
          (cons 'cursor #f)
          (cons 'has_more #f))))

(define (direct-dispatch serving method params)
  "One protocol method, as the host operation it names. METHOD is the message's element
name, kebab-case: `session-prompt` for a method the document names `session/prompt`."
  (define host (serving-host serving))
  (define (sid params) (resolve-session host 'protocol (param params "session" #f)))
  (cond
   ((string=? method "session-new")
    ;; protocol.md §Session: session-new allocates a session identifier - a new session,
    ;; never a resume - and attaches the connection that opened it ("session-new attaches
    ;; as well"). (An external key, when the wire carries one, is kept as the name that key
    ;; maps to; the identifier answered is the new session's own.)
    (let* ((key (param params "session" #f))
           (session (if key
                        (ensure-session host 'protocol key)
                        (new-session host 'protocol)))
           (sid (session-id-value session)))
      (attach-direct! serving sid)
      (wire session)))
   ((string=? method "session-attach")
    (let* ((session (sid params))
           (cursor (param params "cursor" #f))
           (limit (param params "limit" 100))
           (order (param params "order" 'latest)))
      ;; Attaching subscribes this connection and answers one page of the projected history
      ;; with the boundary seq (protocol.md §Attach and history).
      (serving-write! serving
        (lambda ()
          (attach-direct! serving (session-id-value session))
          (let* ((page (history host session cursor limit order))
                 (boundary (assq-ref page 'seq))
                 (key (symbol->string (session-id-value session)))
                 (row (assoc key (seq-table serving))))
            (when (number? boundary)
              (if row (set-cdr! row (max boundary (cdr row)))
                  (set-serving-seq! serving (acons key boundary (seq-table serving)))))
            (wire page))))))
   ((string=? method "session-history")
    (wire (history host (sid params) (param params "cursor" #f)
                   (param params "limit" 100) (param params "order" 'latest))))
   ((string=? method "session-trajectory")
    ;; protocol.md §Trajectory: the record's own entries — the ledger, not the projection.
    (wire (trajectory host (sid params) (param params "cursor" #f)
                      (param params "limit" 100) (param params "order" 'latest))))
   ((string=? method "session-prompt")
    (let* ((session (sid params))
           (text (param params "text" ""))
           (mode (param params "mode" #f))
           (attachments (attachment-ref-values params))
           (options (append (list (cons 'holder (serving-id serving)))
                            (if mode
                                (list (cons 'mode (if (string? mode) (string->symbol mode) mode)))
                                '())
                            (if (pair? attachments) (list (cons 'attachments attachments)) '()))))
      (wire (prompt host session text options))))
   ((string=? method "session-cancel")
    (wire (cancel host (sid params) (list (cons 'holder (serving-id serving))))))
   ((string=? method "session-close")
    (wire (close-session host (sid params))))
   ((string=? method "session-list")
    (wire (session-summaries host (list-sessions host 'protocol #t))))
   ((string=? method "session-models")
    (wire (models host)))
   ((string=? method "skills-catalogue")
    ;; protocol.md §Skills: the skills the deployment offers, or an empty list when it
    ;; offers none.
    (wire (skills-catalogue host)))
   ((string=? method "mcp-servers")
    ;; protocol.md §MCP servers: the servers the deployment declares, or an empty list when
    ;; it declares none.
    (wire (mcp-servers host)))
   ((string=? method "schedule-list")
    ;; protocol.md §Schedules: the schedules the deployment declares, or an empty list when it
    ;; declares none.
    (wire (schedule-list host)))
   ((string=? method "approval-preset")
    ;; protocol.md §Approval: the approval preset the deployment runs, or an empty answer when
    ;; it named none — an absence, not an error.
    (wire (approval-preset host)))
   ((string=? method "project-list")
    ;; protocol.md §Projects: the roster, in creation order.
    (wire (project-list host)))
   ((string=? method "project-create")
    (wire (project-create host (param params "name" "") (param params "description" #f))))
   ((string=? method "project-move")
    ;; The affiliation is the caller's act; the session's record is untouched. The mapping is
    ;; keyed by the session's own identifier (protocol.md §Session: session-new answers that
    ;; identifier), which is the session-id's value.
    (let ((s (sid params))
          (project (param params "project" #f)))
      (wire (project-move host 'protocol (session-id-value s) project))))
   ((string=? method "session-pressure")
    ;; protocol.md §Context pressure: the reading, or nothing when the deployment has none.
    (wire (pressure host (sid params))))
   ((string=? method "session-usage")
    ;; protocol.md §Usage: what the session's calls cost, or nothing when the deployment
    ;; keeps no usage accounting.
    (wire (usage host (sid params))))
   ((string=? method "session-queue")
    ;; protocol.md §Queue: what is waiting in the session's inbox, or an empty list when
    ;; nothing is waiting.
    (wire (queue host (sid params))))
   ((string=? method "session-jobs")
    ;; protocol.md §Jobs: the background jobs this session owns, or an empty list when it
    ;; started none.
    (wire (jobs-reading host (sid params))))
   ((string=? method "session-select-model")
    (wire (select-model host (sid params) (param params "provider" #f)
                        (param params "model" #f) (param params "reasoning" #f))))
   ((string=? method "session-fork")
    ;; the mapping is keyed by the session's own identifier (the value session-new answered,
    ;; a symbol in the store) - the wire hands a string, so resolve it to the keyed value
    (let ((s (sid params)))
      (wire (fork host 'protocol (and s (session-id-value s)) (param params "at" #f)))))
   ((string=? method "session-rewind")
    ;; protocol.md §Fork and rewind: `text` is optional. An absent one — and a blank one —
    ;; means nothing is appended; the default here is #f so "the caller sent none" and
    ;; "the caller sent a blank line" are the same fact rather than a trailing empty message.
    (let ((s (sid params)))
      (wire (rewind host 'protocol (and s (session-id-value s)) (param params "at" #f)
                    (param params "text" #f)))))
   ((string=? method "config-describe")
    (wire (config-describe host)))
   ((string=? method "config-set")
    (wire (config-set host (param params "component" #f)
                      (param params "field" #f) (param params "value" #f))))
   ;; attachments: the bytes travel in chunks on this stream; a message names a reference.
   ((string=? method "attachment-open")
    (let ((att (serving-attachments serving)))
      (unless att (error "protocol-direct: this deployment has no attachment service"))
      (wire ((service-ref att 'upload-open)
             (list 'media-type (string->symbol (param params "media-type" "text/plain")))
             (list 'bytes (or (string->number (param params "bytes" "0")) 0))))))
   ((string=? method "attachment-chunk")
    (let ((att (serving-attachments serving)))
      (unless att (error "protocol-direct: this deployment has no attachment service"))
      (wire ((service-ref att 'upload-chunk)
             (list 'upload-id (param params "upload-id" #f))
             (list 'index (string->number (param params "index" "0")))
             (list 'data (base64-decode (param params "data" "")))))))
   ((string=? method "attachment-status")
    (let ((att (serving-attachments serving)))
      (unless att (error "protocol-direct: this deployment has no attachment service"))
      (wire ((service-ref att 'upload-status)
             (list 'upload-id (param params "upload-id" #f))))))
   ((string=? method "attachment-abort")
    (let ((att (serving-attachments serving)))
      (unless att (error "protocol-direct: this deployment has no attachment service"))
      (wire ((service-ref att 'upload-abort)
             (list 'upload-id (param params "upload-id" #f))))))
   ((string=? method "attachment-commit")
    (let ((att (serving-attachments serving)))
      (unless att (error "protocol-direct: this deployment has no attachment service"))
      (let ((result ((service-ref att 'upload-commit)
                     (list 'upload-id (param params "upload-id" #f))
                     (list 'digest (param params "digest" #f)))))
        ;; The storage service tags a committed reference as
        ;; `(attachment-ref (id ...) ...)`; the wire exposes the reference object,
        ;; not a heterogeneous array whose first item is the tag.
        (wire (if (and (pair? result) (eq? (car result) 'attachment-ref))
                  (cdr result)
                  result)))))
   ((string=? method "attachment-get")
    (let* ((att (serving-attachments serving))
           (id (param params "id" #f))
           (offset (string->number (param params "offset" "0")))
           (length (param params "length" #f)))
      (unless att (error "protocol-direct: this deployment has no attachment service"))
      (let* ((bytes ((service-ref att 'read) (list 'id id)))
             (total (string-length bytes))
             (from (if offset (min offset total) 0))
             (slice (if length
                        (substring bytes from (min (+ from (string->number length)) total))
                        (substring bytes from total))))
        (wire (list (cons 'data (base64-encode slice))
                    (cons 'bytes total))))))
   (else (error "protocol-direct: no such method" method))))

;;; ---------------------------------------------------------------------------
;;; Serving one connection
;;; ---------------------------------------------------------------------------
;;;
;;; A connection reads a line, answers it, and stays attached until its input ends — the same
;;; loop a wire serves with. The host's attach table gives us the request round trip: a
;;; request frame this reader sees carrying an id and no method settles a pending request and
;;; is not dispatched as a method (session-ownership.md).

(define (attach-direct! serving sid)
  (unless (member sid (serving-attached serving))
    (host-attach! (serving-host serving) sid
                  (list (serving-id serving) (serving-out serving) serving direct-settled!))
    (set-serving-attached! serving (cons sid (serving-attached serving)))))

(define connection-counter 0)
(define (fresh-holder)
  "A fresh holder name for one served connection."
  (set! connection-counter (+ connection-counter 1))
  (string-append "direct-" (number->string connection-counter)))


(define (connection-serving connection)
  (and (list? connection) (>= (length connection) 3)
       (direct-serving? (caddr connection)) (caddr connection)))

(define (direct-write-request serving hid kind payload connection)
  "The XML document of one `session-request`, written to CONNECTION's output.
   The id on the wire is a protocol id; HID (the host's own id) is what an answer is
   settled against, so the two are remembered against each other on the serving."
  (let* ((serving (or (connection-serving connection) serving))
         (wid (new-id))
         (out (cadr connection)))
    (serving-write!
     serving
     (lambda ()
       (with-mutex (serving-reqids-lock serving)
         (set-serving-reqids! serving (acons wid hid (or (serving-reqids0 serving) '()))))
       (display
        (sxml->text
         `(session-request (@ (id ,wid) (xmlns ,*namespace*))
                           ,@(if (current-turn-session)
                                 (list (list 'session (wire (current-turn-session))))
                                 '())
                           (kind ,(symbol->string kind))
                           ;; the payload is host data (an alist); wire turns it into SXML
                           ;; elements. host-wire-payload answers an alist of dotted pairs,
                           ;; which sxml->xml cannot walk (it for-eaches and trips on the pair).
                           (request ,@(if (list? (wire payload)) (wire payload) (list (wire payload))))))
        out)
       (force-output out)))))

(define (direct-settled! conn hid sid)
  (let ((s (connection-serving conn)))
    (when s
      (serving-write! s
        (lambda ()
          (with-mutex (serving-reqids-lock s)
            (let* ((ids (or (serving-reqids0 s) '()))
                   (row (find (lambda (x) (equal? hid (cdr x))) ids)))
              (when row
                (set-serving-reqids! s (delq row ids))
              (display (sxml->text
                        `(session-request-settled (@ (xmlns ,*namespace*))
                                                  (session ,(wire sid))
                                                  (request-id ,(car row))))
                       (serving-out s))
              (force-output (serving-out s))))))))))

(define (direct-write-update serving session-id event)
  "One event as a `session-update` document on this connection's output, with `seq`.
   A text delta's `message-id` is shared by the pieces of the message it belongs to
   (protocol.md §Updates); a `done` event ends that message."
  (serving-write! serving
   (lambda ()
    (let* ((n (next-seq! serving session-id))
         (mid (serving-message-id-for! serving event))
         (frame (wire-update serving event mid))
         (frame (cons (list 'seq n)
                      (filter (lambda (p) (not (equal? (car p) 'seq))) frame))))
       (display
        (sxml->text
         `(session-update (@ (xmlns ,*namespace*)) (session ,(wire session-id)) ,@frame))
        (serving-out serving))
       (force-output (serving-out serving))))))

(define (direct-write-capability-refresh serving)
  "The `capability-refresh` notification: the server's capability set has changed, so the
   client sends hello again (protocol.md §Handshake)."
  (serving-write!
   serving
   (lambda ()
     (display
      (sxml->text `(capability-refresh (@ (xmlns ,*namespace*))))
      (serving-out serving))
     (force-output (serving-out serving)))))

(define (direct-notifier serving session-id)
  "The writer a deployment's event sink calls for SESSION-ID: one session/update per event.
A notification carries no id: the client does not reply to one."
  (lambda (event)
    (let* ((sid (if (string? session-id) (string->symbol session-id) session-id))
           (peers (filter-map connection-serving (host-attached (serving-host serving) sid))))
      (for-each (lambda (peer)
                  (catch 'system-error
                    (lambda () (direct-write-update peer session-id event))
                    (lambda _ #f)))
                (if (null? peers) (list serving) peers)))))

(define *protocol-version* "0.0.1")

;;; An id is <YYYYMMDD>_<16 hex>: the UTC date, an underscore, sixteen hex digits
;;; (protocol.md §Transport).

(define (new-id)
  "A fresh protocol id: the UTC date, an underscore, sixteen hex digits."
  (let* ((d (current-date 0))
         (day (string-pad (number->string (date-year d)) 4 #\0))
         (mon (string-pad (number->string (date-month d)) 2 #\0))
         (dom (string-pad (number->string (date-day d)) 2 #\0))
         (hex "0123456789abcdef"))
    (let loop ((n 16) (acc '()))
      (if (zero? n)
          (string-append day mon dom "_" (list->string acc))
          (loop (- n 1) (cons (string-ref hex (random 16)) acc))))))

(define (id-valid? s)
  "Whether S is an id: <YYYYMMDD>_<16 hex>."
  (and (string? s)
       (= (string-length s) (%id-length))
       (char=? (string-ref s 8) #\_)
       (let loop ((i 0))
         (cond ((= i 8) (hex-loop s 9 16))
               ((char-numeric? (string-ref s i)) (loop (+ i 1)))
               (else #f)))))

(define (%id-length) 25)

(define (hex-loop s i n)
  "Whether all N characters of S starting at I are lowercase hex digits."
  (if (zero? n)
      #t
      (let ((c (string-ref s i)))
        (if (or (char-numeric? c)
                (and (char>=? c #\a) (char<=? c #\f)))
            (hex-loop s (+ i 1) (- n 1))
            #f))))

(define (list-item-values children name)
  "The text of every <item> child of the element called NAME (a list is repeated <item>s)."
  (let ((p (assq name children)))
    (if p
        (let ((items (cdr p)))
          (if (and (list? items) (every (lambda (e) (and (pair? e) (eq? (car e) 'item))) items))
              (map cadr items)
              '()))
        '())))

(define (server-capabilities)
  "What this harness says it can do, in its hello."
  '("streaming" "tool-calls" "approval" "questions" "cancel"))

;;; protocol.md §Handshake: a hello carries the program versions of each side, so a surface
;;; can tell the reader what it reached. The wire version governs compatibility; these are
;;; the program's statement about itself, and a difference is reported, never refused.
;;;
;;; The values are the build's to supply, not this source tree's to hard-code: a packaged
;;; tree is built with them, and a source tree that was not says so. `EUTOPIA_RELEASE` is the
;;; release and tag the build came from; `EUTOPIA_COMMIT` is the commit behind it, which a
;;; build that is not the official release needs so a reader can name what they are running.
;;; A value nothing supplied is absent from the hello — the surface shows that this build did
;;; not say, which is a different fact from a version that is empty.
(define (build-environment name)
  (let ((value (getenv name)))
    (and value (not (string=? value "")) value)))

(define (server-versions)
  "What this build states about itself, as the hello's `versions` element."
  (let* ((release (build-environment "EUTOPIA_RELEASE"))
         (commit (build-environment "EUTOPIA_COMMIT"))
         (dirty (build-environment "EUTOPIA_DIRTY"))
         (fields (append (if release (list (list 'release release)) '())
                         (if commit (list (list 'commit commit)) '())
                         ;; `dirty: true` on a build from a modified tree — the same fact DSH
                         ;; records in an artifact manifest, and the reason a build is not
                         ;; tagged as a release. The wire writes a scalar as text, so it is
                         ;; stated as the string the document names rather than as a Scheme
                         ;; boolean: a #t in SXML would be written as an empty element.
                         (if dirty (list (list 'dirty dirty)) '()))))
    (and (pair? fields) (cons 'versions fields))))

(define (direct-hello-reply serving children)
  "The server's own hello: the same shape the client sent, the harness's own kind and set.
   An empty capability intersection is refused, so a client that shares nothing gets no
   agreement."
  (let* ((kind "harness")
         (caps (server-capabilities))
         (client-caps (list-item-values children 'capabilities))
         (versions (server-versions))
         (common (filter (lambda (c) (member c client-caps)) caps)))
    (if (null? common)
        (cons 'error (list (list 'code "failed-precondition")
                           (list 'message "no capability in common")))
        (append (list (list 'protocol *protocol-version*)
                      (list 'kind kind))
                (if versions (list versions) '())
                (list (cons 'capabilities (map (lambda (c) (list 'item c)) common)))))))

;; A browser session, not a connection: a token the harness issued when an account was
;; admitted, answering the same authorise decision on a later connection (protocol.md
;; §Admission). The table belongs to the harness process, so a page reload — which is a new
;; socket connection — resumes the account rather than asking for the password again.
;;
;; A module-level box with a lock, not a parameter: a threading parameter is bound per
;; thread in Guile, so a table a login thread wrote would be empty in the thread a later
;; connection runs on — the token would be issued and never found.
(define *sessions* (list '()))
(define *sessions-lock* (make-mutex))

(define (sessions-box)
  "The session table. A one-element list is the box: a parameter would be per-thread."
  *sessions*)

(define (session-issue! authorise)
  "Register AUTHORISE under a fresh opaque token, and answer the token.

   AUTHORISE is the decision the login produced: a procedure of (component field) answering
   whether the account may write that field, or #f when the account may write nothing."
  (let* ((hex "0123456789abcdef")
         (token (let loop ((n 32) (acc '()))
                  (if (zero? n)
                      (list->string acc)
                      (loop (- n 1) (cons (string-ref hex (random 16)) acc))))))
    (with-mutex *sessions-lock*
      (set-car! *sessions* (acons token authorise (car *sessions*))))
    token))

(define (session-resume token)
  "The decision TOKEN was issued for, or #f when the token names no live session."
  (and (string? token)
       (with-mutex *sessions-lock*
         (let ((p (assoc token (car *sessions*))))
           (and p (cdr p))))))

(define (session-revoke! token)
  "Forget TOKEN. An unknown token is not an error: a session already gone cannot be revoked
   twice."
  (with-mutex *sessions-lock*
    (set-car! *sessions* (filter (lambda (p) (not (equal? (car p) token))) (car *sessions*))))
  #t)

(define (admission-error code)
  (cons 'error (list (list 'code code) (list 'message code))))

(define (direct-reply serving method params id)
  "The XML document answering one method call: the method's element with the request's id
as its attribute and a `<result>` or `<error>` child."
  (cond
   ((string=? method "access-login")
    (catch #t
      (lambda ()
        (let ((allow (and (serving-login serving) (not (serving-authorise serving))
                          ((serving-login serving) (param params "username" #f)
                                                   (param params "password" #f)))))
          (if allow
              ;; protocol.md §Admission: the login answers the token, and the token is what
              ;; a later connection resumes with. The decision stays bound to this
              ;; connection as well (a client that never sends the token still works).
              (begin (set-serving-authorise! serving allow)
                     (cons 'result (session-issue! allow)))
              (admission-error "unauthenticated"))))
      (lambda _ (admission-error "unauthenticated"))))
   ((string=? method "access-resume")
    ;; protocol.md §Admission: a later connection resumes the account a live token was
    ;; issued for, so a reload is not a logout. An unknown token is refused like a failed
    ;; login, and the connection stays unauthenticated.
    ;;
    ;; A connection the interface server already resumed on `/events` is authenticated by
    ;; the time the surface asks: answering "admitted" there is idempotent, so the surface
    ;; can ask on every load rather than having to know who already authenticated it.
    (cond
     ((serving-authorise serving) (cons 'result "admitted"))
     ((session-resume (param params "token" #f))
      => (lambda (allow)
           (set-serving-authorise! serving allow)
           (cons 'result "admitted")))
     (else (admission-error "unauthenticated"))))
   ((and (serving-login serving) (not (serving-authorise serving)))
    (admission-error "unauthenticated"))
   ((and (serving-login serving) (string=? method "config-set")
         (not ((serving-authorise serving) (param params "component" #f)
                                           (param params "field" #f))))
    (admission-error "permission-denied"))
   (else
    (catch #t
    (lambda ()
      (let ((value (direct-dispatch serving method (or params '()))))
        (if (and (pair? value) (assq 'reason value))
            (cons 'error (list (list 'code "aborted")
                               (list 'message (cadr (assq 'message value)))
                               (list 'data value)))
            (cons 'result value))))
    (lambda (key . args)
      (cons 'error (list (list 'code "internal")
                         (list 'message (format #f "~a: ~a" key args)))))))))

(define (serving-method-blocks? name)
  "Whether METHOD can wait on work that is not its own.

   `session-prompt` runs a turn, and a turn may wait on an approval or a question; it is the
   one method a connection must not read behind. Every other method answers from state it can
   read now, and a connection that runs them in order sees the order it sent: a client that
   sets a config field and then describes the config is answered the new value, not whichever
   thread finished first. `session-cancel` is not blocking either, and must not be: it is
   what ends a waiting turn."
  (string=? name "session-prompt"))

(define (serving-write-reply! serving out name id reply)
  "Write one reply document: NAME's element, ID as its only attribute, the reply's single
   child. Every write goes through the serving's lock (protocol.md §Transport: one writer
   per connection)."
  (serving-write!
   serving
   (lambda ()
     (display
      (sxml->text
       (list (string->symbol name)
             (list '@ (list 'id (or id "")) (list 'xmlns *namespace*))
             reply))
      out)
     (force-output out))))

(define* (direct-serve serving #:optional (in (current-input-port)) (out (current-output-port)))
  "Serve one direct connection until its input ends. One message is one XML document; a
document carrying an id and a result child is a client's answer to a server request."
  (let ((workers '()))   ; the method threads in flight; joined when the input ends
    (let loop ()
      (let ((doc (catch #t (lambda () (read-document in)) (lambda (key . args) #f))))
        (cond
         ((eof-object? doc)
          ;; A socket peer is gone; a finite stdio input still has a live output.
          (when (eq? in out)
            (with-mutex (serving-write-lock serving)
              (set-serving-disconnected! serving #t)))
          ;; A connection that ended is no longer attached to anything. Let the methods
          ;; already running finish and write their replies before this returns: a
          ;; synchronous caller (a test, a launcher) reads the port afterwards.
          (for-each (lambda (session-id)
                      (host-detach! (serving-host serving) session-id (serving-id serving)))
                    (serving-attached serving))
          ;; host-detach! has already marked this connection as disconnected for every
          ;; pending request on the attached sessions. The wire-id map is only for answers
          ;; and settled notifications; discard it without settling a second time.
          (with-mutex (serving-reqids-lock serving)
            (set-serving-reqids! serving '()))
          (for-each (lambda (th) (catch #t (lambda () (join-thread th)) (lambda (k . a) #f)))
                    workers))
         ((not doc)
          ;; Not a document: the parser did not consume it. Drop a line so the loop advances.
          (read-line in)
          (loop))
         (else
          (let* ((name (symbol->string (car doc)))
               (has-attrs? (and (pair? (cdr doc)) (pair? (cadr doc))
                                (eq? (car (cadr doc)) '@)))
               (attrs (if has-attrs? (cdr (cadr doc)) '()))
               (id (let ((p (assq 'id attrs))) (and p (cadr p))))
               (children (if has-attrs? (cddr doc) (cdr doc)))
               (answer (assq 'result children)))
          (cond
           ;; An id must have the protocol's shape: <YYYYMMDD>_<16 hex>.
           ((and id (not (id-valid? id)))
            (display
             (sxml->text
              (list (string->symbol name)
                    (list '@ (list 'id id) (list 'xmlns *namespace*))
                    (list 'error
                          (list (list 'code "invalid-argument")
                                (list 'message "id is not <YYYYMMDD>_<16 hex>")))))
             out)
            (force-output out))
           ;; An answer settles a pending request; it is not dispatched as a method.
           ((and id answer)
            ;; Only a wire id sent to this connection may settle the request.
            (let ((rid (with-mutex (serving-reqids-lock serving)
                         (assoc id (or (serving-reqids0 serving) '())))))
              (when rid (host-settle! (serving-host serving) (cdr rid) (cadr answer)))))
           ;; hello: the first message on a connection; answered with the server's own, and
           ;; accepted again at any time to renegotiate.
           ((string=? name "hello")
            (let ((reply (direct-hello-reply serving children)))
              (if (and (pair? reply) (eq? (car reply) 'error))
                  ;; an empty capability intersection: refused, and the connection is not
                  ;; greeted.
                  (begin
                    (display
                     (sxml->text
                      (list 'hello
                            (list '@ (list 'id (or id "")) (list 'xmlns *namespace*))
                            reply))
                     out)
                    (force-output out))
                  (begin
                    (set-serving-greeted! serving #t)
                    (display
                     (sxml->text
                      (list 'hello
                            (list '@ (list 'id (or id "")) (list 'xmlns *namespace*))
                            (list 'result reply)))
                     out)
                    (force-output out)))))
           ;; before hello, nothing else is accepted.
           ((not (serving-greeted? serving))
            (display
             (sxml->text
              (list (string->symbol name)
                    (list '@ (list 'id (or id "")) (list 'xmlns *namespace*))
                    (list 'error
                          (list (list 'code "failed-precondition")
                                (list 'message "hello first")))))
             out)
            (force-output out))
           (else
            ;; protocol.md §Transport: a connection serves while it pushes. The method's
            ;; work may block (a prompt waiting on an approval), so it runs on its own
            ;; thread and the reading loop goes straight back to the port. The reply is
            ;; written under the serving's write lock (one writer per connection).
            ;;
            ;; A method that answers from state it can read now is answered here, in the
            ;; order the client sent it: §Transport "a client that sends a second prompt
            ;; while the first is running has it answered in its turn", and the same holds
            ;; for every pair of calls a client relies on. Only a blocking method takes a
            ;; thread.
            (if (serving-method-blocks? name)
                (let ((th (call-with-new-thread
                           (lambda ()
                             (serving-write-reply!
                              serving out name id
                              (let ((reply (direct-reply serving name children id)))
                                (list (car reply) (cdr reply))))))))
                  (set! workers (cons th workers)))
                (serving-write-reply!
                 serving out name id
                 (let ((reply (direct-reply serving name children id)))
                   (list (car reply) (cdr reply)))))))
        (loop)))))))
  #t)
;;; ---------------------------------------------------------------------------
;;; The component
;;; ---------------------------------------------------------------------------

;; A private listener belongs to the harness, not to any one tab. The parent
;; pipe carries the ready path and is closed when the launcher goes away.
(define (serve-local host attachments in out access home run-client)
  (let* ((users ((service-ref access 'load) home))
         (admit (service-ref access 'admit))
         (outcome (service-ref access 'outcome))
         (can-set? (service-ref access 'can-set?))
         (base (or (getenv "XDG_RUNTIME_DIR") (getenv "TMPDIR") "/tmp"))
         (dir (mkdtemp (string-append base "/eu.XXXXXX")))
         (path (string-append dir "/wire"))
         (listener (socket AF_UNIX SOCK_STREAM 0)))
    (dynamic-wind
      (lambda () #t)
      (lambda ()
        ;; A peer can disappear between a readiness check and the write.
        ;; Report EPIPE to that worker instead of killing every session.
        (sigaction SIGPIPE SIG_IGN)
        (chmod dir #o700)
        (fcntl listener F_SETFD FD_CLOEXEC)
        (bind listener AF_UNIX path)
        (chmod path #o600)
        (listen listener 32)
        (write path out) (newline out) (force-output out)
        (let loop ()
          (let ((ready (car (select (list listener in) '() '()))))
            (unless (memq in ready)
              (let* ((port (car (accept listener)))
                     (client (make-direct-serving host port port (fresh-holder)
                                                  attachments #f (make-mutex) (make-mutex))))
                (fcntl port F_SETFD FD_CLOEXEC)
                (set-serving-login! client
                  (lambda (username password)
                    (let ((decision (admit users `((username . ,username)
                                                   (password . ,password)))))
                      (and (eq? (outcome decision) 'admitted)
                           (lambda (component field) (can-set? decision component field))))))
                (call-with-new-thread
                 (lambda ()
                   (dynamic-wind
                     (lambda () #t)
                     (lambda ()
                       (if run-client
                           (run-client (lambda (sid) (direct-notifier client sid))
                                       (lambda () (direct-serve client port port)))
                           (direct-serve client port port)))
                     (lambda () (close-port port))))))
              (loop)))))
      (lambda ()
        (close-port listener)
        (when (file-exists? path) (delete-file path))
        (rmdir dir)))))

(define* (protocol-direct-service host in out #:optional attachments)
  "What a consumer of this component may call: the serving over HOST on a connection.
   ATTACHMENTS is the eutopia-attachment service, when the deployment has one."
  (let ((serving (make-direct-serving host in out (fresh-holder) attachments #f (make-mutex) (make-mutex))))
    (list 'service
          (cons 'serving serving)
          (cons 'serve (lambda () (direct-serve serving in out)))
          (cons 'serve-local (lambda (access home runner)
                               (serve-local host attachments in out access home runner)))
          (cons 'write-update (lambda (session-id event)
                                (direct-write-update serving session-id event)))
          (cons 'notifier (lambda (session-id) (direct-notifier serving session-id)))
          (cons 'write-request (lambda (id kind payload connection)
                                (direct-write-request serving id kind payload connection)))
          (cons 'in in)
          (cons 'out out))))

(define (protocol-direct-effect-body ctx config)
  "The effect body: the direct wire over the host on the context. The attachment service,
   when the deployment loads one, is read by key and handed to the serving."
  (let ((host-service (ctx-ref/unchecked ctx 'eutopia-protocol-host #f))
        (attachments (ctx-ref/unchecked ctx 'eutopia-attachment #f)))
    (unless host-service
      (error "protocol-direct: no protocol host on the context"))
    (let ((host (let ((p (assq 'host (cdr host-service)))) (and p (cdr p)))))
      (ctx-provide ctx 'eutopia-protocol-direct
                   (protocol-direct-service host (current-input-port) (current-output-port)
                                            attachments))
      host)))
