(require "helix/components.scm")
(require "helix/misc.scm")
(require "helix/editor.scm")
(require "helix/static.scm")
(require "helix/ext.scm")
(require (prefix-in helix.config. "helix/configuration.scm"))
(require (prefix-in helix. "helix/commands.scm"))
(require "notify/notify.scm")
(require "glyph/glyph.scm")

(define (forest-info msg)
  (notify msg #:title "forest.hx"))

(define (forest-error msg)
  (notify msg #:severity 'error #:title "forest.hx"))

(define *forest-width* 32) ;
(define *forest-min-width* 16)
(define *forest-max-width* 60)
(define *forest-search-height* 3)
(define *forest-side* 'left) ; left or right set with forest-configure!

(define *forest-ignore-set*
  (hashset ".git" "target" ".direnv" "node_modules" "__pycache__" ".hg"))

(define *forest-active* #f)
(define *forest-focused* #f)
(define *forest-tree* '())
(define *forest-cursor* 0)
(define *forest-window-start* 0)
(define *forest-visible-height* 30)
(define *forest-directories* (hash))
(define *forest-query* "")
(define *forest-all-files* '())
(define *forest-search-results* '())
(define *forest-typing?* #f)
(define *forest-current-path* #f)
(define *forest-hooks-installed?* #f)
(define *forest-pending-g?* #f)
(define *forest-pending-z?* #f)
(define *forest-jump-active?* #f)
(define *forest-jump-input* "")
(define *forest-jump-chars* '())
(define *forest-last-rect* #f)

(provide forest-open)
(provide forest-configure!)

;;@doc
;; Set whic side the file tree renders on
(define (forest-configure! side)
  (set! *forest-side* side))

(define (forest-take lst n)
  (if (or (null? lst) (<= n 0)) '() (cons (car lst) (forest-take (cdr lst) (- n 1)))))

(define (forest-drop lst n)
  (if (or (null? lst) (<= n 0)) lst (forest-drop (cdr lst) (- n 1))))

(define (forest-truncate s max-w)
  (if (<= (string-length s) max-w)
      s
      (string-append (substring s 0 (max 0 (- max-w 1))) "…")))

(define (forest-repeat-str s n)
  (if (<= n 0) "" (string-append s (forest-repeat-str s (- n 1)))))

(define (forest-list-contains? lst item)
  (cond [(null? lst) #f]
        [(equal? (car lst) item) #t]
        [else (forest-list-contains? (cdr lst) item)]))

(define (forest-command-name->string command-name)
  (cond [(string? command-name) command-name]
        [(symbol? command-name) (symbol->string command-name)]
        [else ""]))

;; strips the workspace prefix so prompts show a short path instead of the full one
(define (forest-relpath path)
  (define prefix (string-append (helix-find-workspace) (path-separator)))
  (if (and (>= (string-length path) (string-length prefix))
           (equal? (substring path 0 (string-length prefix)) prefix))
      (substring path (string-length prefix) (string-length path))
      path))

(define (forest-searching?) (not (equal? *forest-query* "")))

;; dirs before files, alphabetic oder
(define (forest-sort-entries lst)
  (define dirs (sort (filter is-dir? lst) string<?))
  (define files (sort (filter (lambda (p) (not (is-dir? p))) lst) string<?))
  (append dirs files))

(define (forest-dir-marker path)
  (if (hash-contains? *forest-directories* path)
      (if (hash-try-get *forest-directories* path) "▶ " "▼ ")
      "▶ "))

(define (forest-build-tree!)
  (define result '())
  (define (walk path depth)
    (define name (file-name path))
    (unless (hashset-contains? *forest-ignore-set* name)
      (define indent (forest-repeat-str "  " depth))
      (define marker (if (is-dir? path) (forest-dir-marker path) "  "))
      (set! result (cons (list path indent marker name) result))
      (when (is-dir? path)
        (unless (hash-contains? *forest-directories* path)
          (set! *forest-directories* (hash-insert *forest-directories* path (> depth 0))))
        (unless (hash-try-get *forest-directories* path)
          (for-each (lambda (child) (walk child (+ depth 1)))
                    (forest-sort-entries (read-dir path)))))))
  (walk (helix-find-workspace) 0)
  (set! *forest-tree* (reverse result)))

(define (forest-parent-path path)
  (trim-end-matches path (string-append (path-separator) (file-name path))))

(define (forest-half-floor n)
  (let loop ([n n] [h 0])
    (if (< n 2) h (loop (- n 2) (+ h 1)))))

(define (forest-exact-index n)
  (inexact->exact (floor n)))

(define (forest-max-window-start count)
  (max 0 (- count *forest-visible-height*)))

(define (forest-centered-window-start idx count)
  (forest-exact-index
   (min (forest-max-window-start count)
        (max 0 (- idx (forest-half-floor *forest-visible-height*))))))

;; marks every old dir between the workspace root and path as open
(define (forest-open-ancestors-for-file! path)
  (define ws (helix-find-workspace))
  (define ws-prefix (string-append ws (path-separator)))
  (when (and (string? path)
             (>= (string-length path) (string-length ws-prefix))
             (equal? (substring path 0 (string-length ws-prefix)) ws-prefix))
    (define (open-up! p)
      (define parent (forest-parent-path p))
      (set! *forest-directories* (hash-insert *forest-directories* parent #f))
      (unless (equal? parent ws)
        (open-up! parent)))
    (open-up! path)))

;; moves the cursor to the file path, returning #t when found
(define (forest-seek-file! path)
  (if (string? path)
      (let ([idx
             (let loop ([items *forest-tree*] [i 0])
               (cond [(null? items) #f]
                     [(equal? (car (car items)) path) i]
                     [else (loop (cdr items) (+ i 1))]))])
        (if idx
            (begin
              (set! *forest-cursor* idx)
              (set! *forest-window-start*
                    (forest-centered-window-start idx (length *forest-tree*)))
              #t)
            #f))
      #f))

(define (forest-current-document-path)
  (with-handler
    (lambda (_) #f)
    (if (editor-focused-buffer-area)
        (let* ([focus (editor-focus)]
               [focus-doc-id (editor->doc-id focus)])
          (editor-document->path focus-doc-id))
        #f)))

(define (forest-reveal-path! path)
  (if (string? path)
      (begin
        (forest-open-ancestors-for-file! path)
        (forest-build-tree!)
        (forest-seek-file! path))
      #f))

(define (forest-reveal-current-file!)
  (define path (forest-current-document-path))
  (when (forest-reveal-path! path)
    (set! *forest-current-path* path)))

(define (forest-should-sync-current-file?)
  (and *forest-active*
       (not *forest-focused*)
       (not *forest-typing?*)
       (not (forest-searching?))))

(define *forest-view-teardown-commands*
  '("quit" "q" "quit!" "q!"
    "quit-all" "qa" "quit-all!" "qa!"
    "write-quit" "wq" "write-quit!" "wq!"
    "write-quit-all" "wqa" "xa" "write-quit-all!" "wqa!" "xa!"
    "exit" "x" "xit" "exit!" "x!" "xit!"
    "cquit" "cq" "cquit!" "cq!"
    "buffer-close" "bc" "bclose" "buffer-close!" "bc!" "bclose!"
    "buffer-close-others" "bco" "bcloseother"
    "buffer-close-others!" "bco!" "bcloseother!"
    "buffer-close-all" "bca" "bcloseall"
    "buffer-close-all!" "bca!" "bcloseall!"
    "write-buffer-close" "wbc" "write-buffer-close!" "wbc!"))

(define (forest-view-teardown-command? command-name)
  (forest-list-contains? *forest-view-teardown-commands*
                         (forest-command-name->string command-name)))

(define (forest-sync-path! path)
  (when (and (forest-should-sync-current-file?)
             (string? path)
             (not (equal? path *forest-current-path*)))
    (when (forest-reveal-path! path)
      (set! *forest-current-path* path))))

(define (forest-sync-current-file!)
  (when (forest-should-sync-current-file?)
    (forest-sync-path! (forest-current-document-path))))

(define (forest-sync-document! doc-id)
  (forest-sync-path!
   (with-handler
     (lambda (_) #f)
     (editor-document->path doc-id))))

(define (forest-post-command-sync! command-name)
  (unless (forest-view-teardown-command? command-name)
    (forest-sync-current-file!)))

(define (forest-install-hooks!)
  (unless *forest-hooks-installed?*
    (set! *forest-hooks-installed?* #t)
    (register-hook 'document-opened
                   (lambda (doc-id) (forest-sync-document! doc-id)))
    (register-hook 'document-focus-lost
                   (lambda (_doc-id) (forest-sync-current-file!)))
    (register-hook 'post-command
                   forest-post-command-sync!)))

;; flat recursive file list for search
;; researches files independent of the fold state
(define (forest-scan-files!)
  (define root (helix-find-workspace))
  (define root-prefix (string-append root (path-separator)))
  (define acc '())
  (define (walk dir)
    (for-each
     (lambda (p)
       (define name (file-name p))
       (unless (hashset-contains? *forest-ignore-set* name)
         (if (is-dir? p)
             (walk p)
             (set! acc (cons p acc)))))
     (with-handler (lambda (_) '()) (read-dir dir))))
  (walk root)
  (set! *forest-all-files*
        (sort (map (lambda (p) (substring p (string-length root-prefix) (string-length p))) acc)
              string<?)))

(define (forest-active-count)
  (if (forest-searching?) (length *forest-search-results*) (length *forest-tree*)))

(define (forest-cursor-down!)
  (define n (forest-active-count))
  (when (< *forest-cursor* (- n 1))
    (set! *forest-cursor* (+ *forest-cursor* 1))
    (when (> *forest-cursor* (+ *forest-window-start* (- *forest-visible-height* 1)))
      (set! *forest-window-start* (+ *forest-window-start* 1)))))

(define (forest-cursor-up!)
  (when (> *forest-cursor* 0)
    (set! *forest-cursor* (- *forest-cursor* 1))
    (when (< *forest-cursor* *forest-window-start*)
      (set! *forest-window-start* (- *forest-window-start* 1)))))

(define (forest-cursor-top!)
  (set! *forest-cursor* 0)
  (set! *forest-window-start* 0))

(define (forest-cursor-bottom!)
  (define n (forest-active-count))
  (when (> n 0)
    (set! *forest-cursor* (- n 1))
    (set! *forest-window-start*
          (max 0 (- *forest-cursor* (- *forest-visible-height* 1))))))

(define (forest-center-cursor!)
  (define count (forest-active-count))
  (when (> count 0)
    (set! *forest-window-start*
          (forest-centered-window-start *forest-cursor* count))))

(define *forest-default-jump-label-alphabet* "abcdefghijklmnopqrstuvwxyz")

(define (forest-string->chars s)
  (let loop ([i 0] [acc '()])
    (if (>= i (string-length s))
        (reverse acc)
        (loop (+ i 1) (cons (string-ref s i) acc)))))

(define (forest-jump-label-alphabet)
  (define raw
    (with-handler
      (lambda (_) *forest-default-jump-label-alphabet*)
      (helix.config.get-config-option-value "jump-label-alphabet")))
  (cond
    [(string? raw) (forest-string->chars raw)]
    [(list? raw)
     (filter char?
             (map (lambda (item)
                    (cond [(char? item) item]
                          [(and (string? item) (= (string-length item) 1)) (string-ref item 0)]
                          [else #f]))
                  raw))]
    [else (forest-string->chars *forest-default-jump-label-alphabet*)]))

(define (forest-jump-label-for-index idx)
  (define base (length *forest-jump-chars*))
  (define first (quotient idx base))
  (define second (remainder idx base))
  (if (< first base)
      (string-append (string (list-ref *forest-jump-chars* first))
                     (string (list-ref *forest-jump-chars* second)))
      ""))

(define (forest-visible-count)
  (min *forest-visible-height*
       (max 0 (- (forest-active-count) *forest-window-start*))))

(define (forest-jump-index-for-label label)
  (let loop ([row 0])
    (cond [(>= row (forest-visible-count)) #f]
          [(equal? (forest-jump-label-for-index row) label) (+ *forest-window-start* row)]
          [else (loop (+ row 1))])))

(define (forest-enter-jump!)
  (set! *forest-pending-g?* #f)
  (set! *forest-pending-z?* #f)
  (set! *forest-typing?* #f)
  (let ([alphabet (forest-jump-label-alphabet)])
    (set! *forest-jump-chars*
          (if (null? alphabet)
              (forest-string->chars *forest-default-jump-label-alphabet*)
              alphabet)))
  (set! *forest-jump-active?* #t)
  (set! *forest-jump-input* ""))

(define (forest-clear-jump!)
  (set! *forest-jump-active?* #f)
  (set! *forest-jump-input* "")
  (set! *forest-pending-g?* #f)
  (set! *forest-pending-z?* #f))

(define (forest-jump-type! ch)
  (set! *forest-jump-input* (string-append *forest-jump-input* (string ch)))
  (when (>= (string-length *forest-jump-input*) 2)
    (define idx (forest-jump-index-for-label *forest-jump-input*))
    (when idx
      (set! *forest-cursor* idx)
      (when (< *forest-cursor* *forest-window-start*)
        (set! *forest-window-start* *forest-cursor*))
      (when (> *forest-cursor* (+ *forest-window-start* (- *forest-visible-height* 1)))
        (set! *forest-window-start*
              (max 0 (- *forest-cursor* (- *forest-visible-height* 1))))))
    (forest-clear-jump!)))

(define (forest-current-entry)
  (if (forest-searching?)
      (and (not (null? *forest-search-results*))
           (let ([rel (list-ref *forest-search-results* (forest-exact-index *forest-cursor*))])
             (cons (string-append (helix-find-workspace) (path-separator) rel) rel)))
      (and (not (null? *forest-tree*))
           (list-ref *forest-tree* (forest-exact-index *forest-cursor*)))))

(define (forest-refresh-search!)
  (set! *forest-search-results*
        (if (forest-searching?) (fuzzy-match *forest-query* *forest-all-files*) '())))

(define (forest-type! ch)
  (set! *forest-query* (string-append *forest-query* (string ch)))
  (forest-refresh-search!)
  (set! *forest-cursor* 0)
  (set! *forest-window-start* 0))

(define (forest-backspace!)
  (define len (string-length *forest-query*))
  (when (> len 0)
    (set! *forest-query* (substring *forest-query* 0 (- len 1))))
  (forest-refresh-search!)
  (set! *forest-cursor* 0)
  (set! *forest-window-start* 0))

;; / starts a new query  and letters stay free for single-key commands
(define (forest-enter-search!)
  (set! *forest-typing?* #t)
  (set! *forest-pending-g?* #f)
  (set! *forest-pending-z?* #f)
  (set! *forest-jump-active?* #f)
  (set! *forest-jump-input* "")
  (set! *forest-query* "")
  (forest-refresh-search!)
  (set! *forest-cursor* 0)
  (set! *forest-window-start* 0))

(define (forest-clear-search!)
  (set! *forest-pending-g?* #f)
  (set! *forest-pending-z?* #f)
  (set! *forest-jump-active?* #f)
  (set! *forest-jump-input* "")
  (set! *forest-query* "")
  (forest-refresh-search!)
  (set! *forest-cursor* 0)
  (set! *forest-window-start* 0))

(define (forest-clamp-active-position!)
  (define count (forest-active-count))
  (if (> count 0)
      (begin
        (set! *forest-cursor* (min *forest-cursor* (- count 1)))
        (set! *forest-window-start*
              (forest-exact-index
               (min (forest-max-window-start count)
                    *forest-window-start*
                    *forest-cursor*)))
        (when (> *forest-cursor* (+ *forest-window-start* (- *forest-visible-height* 1)))
          (set! *forest-window-start*
                (forest-exact-index
                 (min (forest-max-window-start count)
                      (max 0 (- *forest-cursor* (- *forest-visible-height* 1))))))))
      (begin
        (set! *forest-cursor* 0)
        (set! *forest-window-start* 0))))

(define (forest-restore-view-on-focus!)
  (if (forest-searching?)
      (begin
        (forest-refresh-search!)
        (forest-clamp-active-position!))
      (forest-reveal-current-file!)))

;; refreshes the view after an eaction like deletion
(define (forest-refresh-all!)
  (define old *forest-cursor*)
  (forest-build-tree!)
  (forest-scan-files!)
  (forest-refresh-search!)
  (set! *forest-cursor* (min old (max 0 (- (forest-active-count) 1))))
  (forest-clamp-active-position!))

(define (forest-toggle-dir! path)
  (set! *forest-directories*
        (hash-insert *forest-directories* path (not (hash-try-get *forest-directories* path))))
  (define old *forest-cursor*)
  (forest-build-tree!)
  (set! *forest-cursor* (min old (max 0 (- (length *forest-tree*) 1))))
  (forest-clamp-active-position!))

(define (forest-activate!)
  (define entry (forest-current-entry))
  (cond
    [(not entry) event-result/consume]
    [(is-file? (car entry))
     (define path (car entry))
     ;; hand focus to the buffer about to open
     (set! *forest-focused* #f)
     (enqueue-thread-local-callback (lambda () (helix.open path)))
     event-result/close]
    [(is-dir? (car entry))
     (forest-toggle-dir! (car entry))
     event-result/consume]))

(define (forest-unfocus!)
  (set! *forest-focused* #f)
  (set! *forest-pending-g?* #f)
  (set! *forest-pending-z?* #f))

;; leaves the tree focused but pops it off the stack, so the editor gets input again
;; this has to be reachable from inside forest-handle-event-fg directly: while focused,
;; the fg component owns every keypress, so a global leader keymap like space+e never
;; reaches Helix's keymap layer to re-invoke forest-open
(define (forest-switch-to-editor!)
  (forest-unfocus!)
  (pop-last-component-by-name! "forest-fg"))

(define (forest-close!)
  (set! *forest-active* #f)
  (set! *forest-focused* #f)
  (set! *forest-current-path* #f)
  (forest-clear-jump!)
  (pop-last-component-by-name! "forest-fg")
  (pop-last-component-by-name! "forest-bg")
  (enqueue-thread-local-callback
   (lambda ()
     (if (equal? *forest-side* 'right)
         (set-editor-clip-right! 0)
         (set-editor-clip-left! 0)))))

(define (forest-wider!)
  (set! *forest-width* (min *forest-max-width* (+ *forest-width* 2)))
  (helix.redraw '()))

(define (forest-narrower!)
  (set! *forest-width* (max *forest-min-width* (- *forest-width* 2)))
  (helix.redraw '()))

(define *forest-modal-mode* 'input)
(define *forest-modal-label* "")
(define *forest-modal-buffer* "")
(define *forest-modal-callback* #f)

(struct ForestModalState ())

(define (forest-modal-width rect)
  (define content-len (+ (string-length *forest-modal-label*) (string-length *forest-modal-buffer*)))
  (min (- (area-width rect) 4) (max 40 (+ content-len 4))))

(define (forest-modal-origin rect)
  (define w (forest-modal-width rect))
  (define x (quotient (- (area-width rect) w) 2))
  (define y (quotient (- (area-height rect) 3) 2))
  (list x y w))

(define (forest-modal-render state rect frame)
  (define origin (forest-modal-origin rect))
  (define x (list-ref origin 0))
  (define y (list-ref origin 1))
  (define w (list-ref origin 2))
  (define bg-style (theme-scope-ref "ui.background"))
  (define text-style (theme-scope-ref "ui.text"))
  (define modal-area (area x y w 3))
  (buffer/clear-with frame modal-area bg-style)
  (block/render frame modal-area (make-block bg-style bg-style "all" "rounded"))
  (define text (string-append *forest-modal-label* *forest-modal-buffer*))
  (frame-set-string! frame (+ x 1) (+ y 1) (forest-truncate text (- w 2)) text-style))

(define (forest-modal-cursor-fn state rect)
  (if (equal? *forest-modal-mode* 'confirm)
      #f ; single keypress, no caret needed
      (let* ([origin (forest-modal-origin rect)]
             [x (list-ref origin 0)]
             [y (list-ref origin 1)])
        (position (+ y 1) (+ x 1 (string-length *forest-modal-label*) (string-length *forest-modal-buffer*))))))

(define (forest-modal-handle-event state event)
  (define ch (key-event-char event))
  (cond
    [(equal? *forest-modal-mode* 'confirm)
     (define cb *forest-modal-callback*)
     (set! *forest-modal-callback* #f)
     (when cb (enqueue-thread-local-callback (lambda () (cb (and (char? ch) (equal? ch #\y))))))
     event-result/close]
    [(key-event-enter? event)
     (define result *forest-modal-buffer*)
     (define cb *forest-modal-callback*)
     (set! *forest-modal-callback* #f)
     (when cb (enqueue-thread-local-callback (lambda () (cb result))))
     event-result/close]
    [(key-event-escape? event)
     (set! *forest-modal-callback* #f)
     event-result/close]
    [(key-event-backspace? event)
     (define len (string-length *forest-modal-buffer*))
     (when (> len 0)
       (set! *forest-modal-buffer* (substring *forest-modal-buffer* 0 (- len 1))))
     event-result/consume]
    [(char? ch)
     (set! *forest-modal-buffer* (string-append *forest-modal-buffer* (string ch)))
     event-result/consume]
    [else event-result/consume]))

(define (forest-show-modal! mode label initial-value callback)
  (set! *forest-modal-mode* mode)
  (set! *forest-modal-label* label)
  (set! *forest-modal-buffer* initial-value)
  (set! *forest-modal-callback* callback)
  (push-component!
   (new-component! "forest-modal"
                   (ForestModalState)
                   forest-modal-render
                   (hash "handle_event" forest-modal-handle-event
                         "cursor" forest-modal-cursor-fn))))

;; shells out to mv mkdir since steel has no rename builtin
(define (forest-run-mv! from-path to-path)
  (let ([proc (~> (command "mv" (list from-path to-path))
                  with-stdout-piped
                  with-stderr-piped
                  spawn-process)])
    (if (Ok? proc)
        (let ([stderr (read-port-to-string (child-stderr (Ok->value proc)))])
          (when (not (string=? (trim stderr) ""))
            (error (trim stderr))))
        (error "mv: could not spawn process"))))

(define (forest-run-mkdir-p! path)
  (let ([proc (~> (command "mkdir" (list "-p" path))
                  with-stdout-piped
                  with-stderr-piped
                  spawn-process)])
    (if (Ok? proc)
        (let ([stderr (read-port-to-string (child-stderr (Ok->value proc)))])
          (when (not (string=? (trim stderr) ""))
            (error (trim stderr))))
        (error "mkdir: could not spawn process"))))

(define (forest-prompt-create!)
  (define entry (forest-current-entry))
  (when entry
    (define path (car entry))
    (define base (if (is-dir? path)
                      (string-append path (path-separator))
                      (trim-end-matches path (file-name path))))
    (enqueue-thread-local-callback
     (lambda ()
       (forest-show-modal!
        'input
        (string-append "New (end with " (path-separator) " for dir): ")
        (forest-relpath base)
        (lambda (name)
          (define full (string-append (helix-find-workspace) (path-separator) name))
          (with-handler
            (lambda (err) (forest-error (string-append "create failed: " (error-object-message err))))
            (begin
              (if (ends-with? name (path-separator))
                  (forest-run-mkdir-p! full)
                  (begin
                    (helix.vsplit-new)
                    (helix.open full)
                    (helix.write full)
                    (helix.quit)))
              (forest-info (string-append "created " name))))
          (enqueue-thread-local-callback forest-refresh-all!)))))))

(define (forest-prompt-rename!)
  (define entry (forest-current-entry))
  (when entry
    (define path (car entry))
    (define name (file-name path))
    (define dir (trim-end-matches path (string-append (path-separator) name)))
    (enqueue-thread-local-callback
     (lambda ()
       (forest-show-modal!
        'input
        "Rename: "
        name
        (lambda (new-name)
          (when (and (not (equal? new-name "")) (not (equal? new-name name)))
            (with-handler
              (lambda (err) (forest-error (string-append "rename failed: " (error-object-message err))))
              (begin
                (forest-run-mv! path (string-append dir (path-separator) new-name))
                (forest-info (string-append "renamed " name " -> " new-name))))
            (enqueue-thread-local-callback forest-refresh-all!))))))))

(define (forest-prompt-delete!)
  (define entry (forest-current-entry))
  (when entry
    (define path (car entry))
    (define name (file-name path))
    (define kind (if (is-dir? path) "directory" "file"))
    (enqueue-thread-local-callback
     (lambda ()
       (forest-show-modal!
        'confirm
        (string-append "Delete " kind " '" name "'? (y/N) ")
        ""
        (lambda (confirmed?)
          (when confirmed?
            (with-handler
              (lambda (err) (forest-error (string-append "delete failed: " (error-object-message err))))
              (begin
                (if (is-dir? path)
                    (delete-directory! path) ; only works if empty
                    (delete-file! path))
                (forest-info (string-append "deleted " name))))
            (enqueue-thread-local-callback forest-refresh-all!))))))))

(struct ForestBgState ())

;; panel's left edge is 0 when left else put against the right edge
(define (forest-panel-x0 rect w)
  (if (equal? *forest-side* 'right) (- (area-width rect) w) 0))

(define *forest-mouse-left-down* 0)
(define *forest-mouse-scroll-down* 10)
(define *forest-mouse-scroll-up* 11)

(define (forest-panel-width rect)
  (min *forest-width* (area-width rect)))

(define (forest-panel-bounds rect)
  (let* ([w (forest-panel-width rect)]
         [h (area-height rect)]
         [x0 (forest-panel-x0 rect w)])
    (list x0 0 (+ x0 (- w 1)) (- h 1))))

(define (forest-mouse-kind? event kind)
  (and (mouse-event? event) (equal? (event-mouse-kind event) kind)))

(define (forest-mouse-left-down? event)
  (forest-mouse-kind? event *forest-mouse-left-down*))

(define (forest-mouse-scroll? event)
  (and (mouse-event? event)
       (let ([kind (event-mouse-kind event)])
         (or (equal? kind *forest-mouse-scroll-down*)
             (equal? kind *forest-mouse-scroll-up*)))))

(define (forest-mouse-inside-panel? rect event)
  (if (and rect (mouse-event? event))
      (let* ([bounds (forest-panel-bounds rect)]
             [x0 (list-ref bounds 0)]
             [y0 (list-ref bounds 1)]
             [x1 (list-ref bounds 2)]
             [y1 (list-ref bounds 3)]
             [row (event-mouse-row event)]
             [col (event-mouse-col event)])
        (and row col
             (>= col x0) (<= col x1)
             (>= row y0) (<= row y1)))
      #f))

(define (forest-mouse-visible-list-index event)
  (let* ([row (event-mouse-row event)]
         [relative-row (and row (- row *forest-search-height*))]
         [idx (and relative-row (+ *forest-window-start* relative-row))])
    (if (and relative-row
             (>= relative-row 0)
             (< relative-row *forest-visible-height*)
             (< relative-row (forest-visible-count))
             idx
             (< idx (forest-active-count)))
        idx
        #f)))

(define (forest-select-visible-mouse-row! event)
  (let ([idx (forest-mouse-visible-list-index event)])
    (when idx
      (set! *forest-cursor* idx)
      (set! *forest-pending-g?* #f)
      (set! *forest-pending-z?* #f)
      (forest-clear-jump!))
    idx))

(define (forest-config-scroll-lines)
  (define raw
    (with-handler
      (lambda (_) 3)
      (helix.config.get-config-option-value "scroll-lines")))
  (if (number? raw) (max 1 (forest-exact-index (abs raw))) 3))

(define (forest-scroll-window! amount direction)
  (define count (forest-active-count))
  (when (> count 0)
    (define max-start (max 0 (- count *forest-visible-height*)))
    (set! *forest-window-start*
          (forest-exact-index
           (cond
             [(equal? direction 'up) (max 0 (- *forest-window-start* amount))]
             [(equal? direction 'down) (min max-start (+ *forest-window-start* amount))]
             [else *forest-window-start*])))
    (when (< *forest-cursor* *forest-window-start*)
      (set! *forest-cursor* (forest-exact-index *forest-window-start*)))
    (when (> *forest-cursor* (+ *forest-window-start* (- *forest-visible-height* 1)))
      (set! *forest-cursor*
            (forest-exact-index
             (min (- count 1)
                  (+ *forest-window-start* (- *forest-visible-height* 1))))))))

(define (forest-handle-focused-mouse-event state rect event)
  (if rect
      (cond
        [(not (mouse-event? event)) #f]
        [(forest-mouse-left-down? event)
         (if (forest-mouse-inside-panel? rect event)
             (begin
               (forest-select-visible-mouse-row! event)
               event-result/consume)
             (begin
               (forest-switch-to-editor!)
               event-result/ignore-and-close))]
        [(forest-mouse-scroll? event)
         (if (forest-mouse-inside-panel? rect event)
             (begin
               (set! *forest-pending-g?* #f)
               (set! *forest-pending-z?* #f)
               (forest-clear-jump!)
               (forest-scroll-window!
                (forest-config-scroll-lines)
                (if (equal? (event-mouse-kind event) *forest-mouse-scroll-up*) 'up 'down))
               event-result/consume)
             (begin
               (forest-switch-to-editor!)
               event-result/ignore-and-close))]
        [else
         (if (forest-mouse-inside-panel? rect event)
             event-result/consume
             event-result/ignore)])
      #f))

(define (forest-render-separator! frame x h focused-style unfocused-style)
  (define style (if *forest-focused* focused-style unfocused-style))
  (let loop ([y 0])
    (when (< y h)
      (frame-set-string! frame x y "│" style)
      (loop (+ y 1)))))

(define (forest-separator-unfocused-style text-style dir-style)
  (define dir-fg (style->fg dir-style))
  (if dir-fg (style-fg text-style dir-fg) text-style))

(define (forest-render-bg state rect frame)
  (set! *forest-last-rect* rect)
  (define w (forest-panel-width rect))
  (define h (area-height rect))
  (define x0 (forest-panel-x0 rect w))
  (define separator-x (if (equal? *forest-side* 'right) x0 (+ x0 (- w 1))))
  (define content-x0 (if (equal? *forest-side* 'right) (+ x0 1) x0))
  (define content-w (max 1 (- w 1)))
  (set! *forest-visible-height* (max 1 (- h *forest-search-height*)))
  (if (equal? *forest-side* 'right)
      (set-editor-clip-right! w)
      (set-editor-clip-left! w))

  ;; theme components
  (define bg-style (theme-scope-ref "ui.background"))
  (define text-style (theme-scope-ref "ui.text"))
  (define hl-style (theme-scope-ref "ui.menu.selected"))
  (define dir-style (theme-scope-ref "ui.text.info"))
  (define dim-style (style-with-dim (theme-scope-ref "ui.text")))
  (define jump-style (theme-scope-ref "ui.virtual.jump-label"))

  ;; no border for cleaner look
  (define panel-area (area x0 0 w h))
  (buffer/clear-with frame panel-area bg-style)

  (define search-area (area content-x0 0 content-w *forest-search-height*))
  (block/render frame search-area (make-block bg-style bg-style "all" "rounded"))
  (frame-set-string! frame (+ content-x0 1) 1 (forest-truncate *forest-query* (- content-w 2)) text-style)

  (define list-y0 *forest-search-height*)
  (define max-text-w (- content-w 1))

  (if (forest-searching?)
      (if (null? *forest-search-results*)
          (frame-set-string! frame (+ content-x0 1) list-y0 "(no matches)" dim-style)
          (let ([visible (forest-take (forest-drop *forest-search-results* *forest-window-start*)
                                       *forest-visible-height*)])
            (let loop ([items visible] [row 0])
              (unless (or (null? items) (>= row *forest-visible-height*))
                (define abs-idx (+ *forest-window-start* row))
                (define rel (car items))
                (define icon (glyph-icon (file-name rel)))
                (define icon-color (glyph-color (file-name rel)))
                (define y (+ list-y0 row))
                (define hl? (= abs-idx *forest-cursor*))
                (define row-style (if hl? hl-style text-style))
                (define icon-w (string-length icon))
                (define text-x (+ content-x0 icon-w 1))
                (define avail (max 0 (- max-text-w icon-w 1)))
                (when hl?
                  (frame-set-string! frame content-x0 y (make-string content-w #\space) hl-style))
                (frame-set-string! frame content-x0 y icon (glyph-style icon-color #:base row-style))
                (frame-set-string! frame text-x y (forest-truncate rel avail) row-style)
                (when *forest-jump-active?*
                  (frame-set-string! frame text-x y (forest-jump-label-for-index row) jump-style))
                (loop (cdr items) (+ row 1))))))
      (let ([visible (forest-take (forest-drop *forest-tree* *forest-window-start*)
                                   *forest-visible-height*)])
        (let loop ([items visible] [row 0])
          (unless (or (null? items) (>= row *forest-visible-height*))
            (define entry (car items))
            (define abs-idx (+ *forest-window-start* row))
            (define path (list-ref entry 0))
            (define indent (list-ref entry 1))
            (define marker (list-ref entry 2))
            (define name (list-ref entry 3))
            (define prefix (string-append indent marker))
            (define dir? (is-dir? path))
            (define icon (if dir? (glyph-dir-icon name) (glyph-icon name)))
            (define icon-color (if dir? (glyph-dir-color name) (glyph-color name)))
            (define y (+ list-y0 row))
            (define hl? (= abs-idx *forest-cursor*))
            (define row-style (cond [hl? hl-style] [dir? dir-style] [else text-style]))
            (define prefix-w (string-length prefix))
            (define icon-w (string-length icon))
            (define icon-x (+ content-x0 prefix-w))
            (define name-x (+ icon-x icon-w 1))
            (define avail (max 0 (- max-text-w prefix-w icon-w 1)))
            (when hl?
              (frame-set-string! frame content-x0 y (make-string content-w #\space) hl-style))
            (frame-set-string! frame content-x0 y prefix row-style)
            (frame-set-string! frame icon-x y icon (glyph-style icon-color #:base row-style))
            (frame-set-string! frame name-x y (forest-truncate name avail) row-style)
            (when *forest-jump-active?*
              (frame-set-string! frame name-x y (forest-jump-label-for-index row) jump-style))
            (loop (cdr items) (+ row 1))))))
  (forest-render-separator!
   frame
   separator-x
   h
   text-style
   (forest-separator-unfocused-style text-style dir-style)))

(define (forest-handle-event-bg state event)
  (if (and (not *forest-focused*)
           (forest-mouse-left-down? event)
           (forest-mouse-inside-panel? *forest-last-rect* event))
      (begin
        (set! *forest-focused* #t)
        (forest-select-visible-mouse-row! event)
        (push-component! (forest-make-fg-component))
        event-result/consume)
      ;; makes the editor receive events while the panel is unfocused
      event-result/ignore))

(struct ForestFgState ())

(define (forest-render-fg state rect frame) void) ; bg handles all drawing

;; cursor only needs to appear while actively typing a search query
(define (forest-cursor-fn-fg state area)
  (if *forest-typing?*
      (let* ([w (min *forest-width* (area-width area))]
             [x0 (forest-panel-x0 area w)])
        (position 1 (+ x0 1 (string-length *forest-query*))))
      #f))

(define (forest-handle-event-typing state event)
  (define ch (key-event-char event))
  (cond
    [(key-event-enter? event)
     (set! *forest-typing?* #f)
     (forest-activate!)]
    [(key-event-escape? event)
     ;; leaves the filtered results in place
     ;; stops updating the query
     (set! *forest-typing?* #f)
     event-result/consume]
    [(key-event-backspace? event)
     (forest-backspace!)
     event-result/consume]
    [(char? ch)
     (forest-type! ch)
     event-result/consume]
    [else event-result/consume]))

(define (forest-handle-event-jump state event)
  (define ch (key-event-char event))
  (cond
    [(key-event-escape? event)
     (forest-clear-jump!)
     event-result/consume]
    [(key-event-backspace? event)
     (forest-clear-jump!)
     event-result/consume]
    [(char? ch)
     (forest-jump-type! ch)
     event-result/consume]
    [else
     (forest-clear-jump!)
     event-result/consume]))

(define (forest-handle-event-command state event)
  (define ch (key-event-char event))
  (cond
    [(key-event-down? event) (set! *forest-pending-g?* #f) (set! *forest-pending-z?* #f) (forest-cursor-down!) event-result/consume]
    [(key-event-up? event) (set! *forest-pending-g?* #f) (set! *forest-pending-z?* #f) (forest-cursor-up!) event-result/consume]
    [(key-event-enter? event) (set! *forest-pending-g?* #f) (set! *forest-pending-z?* #f) (forest-activate!)]
    [(key-event-tab? event)
     (set! *forest-pending-g?* #f)
     (set! *forest-pending-z?* #f)
     (define entry (forest-current-entry))
     (when (and entry (is-dir? (car entry))) (forest-toggle-dir! (car entry)))
     event-result/consume]

    [(key-event-escape? event)
     (set! *forest-pending-g?* #f)
     (set! *forest-pending-z?* #f)
     (forest-switch-to-editor!)
     event-result/close] ; pops fg only; bg stays visible

    [(and (char? ch) (equal? ch #\/))
     (set! *forest-pending-g?* #f)
     (set! *forest-pending-z?* #f)
     (forest-enter-search!)
     event-result/consume]

    [(key-event-backspace? event)
     (set! *forest-pending-g?* #f)
     (set! *forest-pending-z?* #f)
     (forest-clear-search!)
     event-result/consume]

    [(and *forest-pending-g?* (char? ch) (equal? ch #\w))
     (forest-enter-jump!)
     event-result/consume]
    [(and *forest-pending-g?* (char? ch) (equal? ch #\e))
     (set! *forest-pending-g?* #f)
     (set! *forest-pending-z?* #f)
     (forest-cursor-bottom!)
     event-result/consume]
    [(and (char? ch) (equal? ch #\g))
     (set! *forest-pending-z?* #f)
     (if *forest-pending-g?*
         (begin
           (set! *forest-pending-g?* #f)
           (forest-cursor-top!))
         (set! *forest-pending-g?* #t))
     event-result/consume]
    [(and (char? ch) (equal? ch #\G))
     (set! *forest-pending-g?* #f)
     (set! *forest-pending-z?* #f)
     (forest-cursor-bottom!)
     event-result/consume]

    [(and *forest-pending-z?* (char? ch) (equal? ch #\z))
     (set! *forest-pending-g?* #f)
     (set! *forest-pending-z?* #f)
     (forest-center-cursor!)
     event-result/consume]
    [(and (char? ch) (equal? ch #\z))
     (set! *forest-pending-g?* #f)
     (set! *forest-pending-z?* #t)
     event-result/consume]

    [(and (char? ch) (equal? ch #\j)) (set! *forest-pending-g?* #f) (set! *forest-pending-z?* #f) (forest-cursor-down!) event-result/consume]
    [(and (char? ch) (equal? ch #\k)) (set! *forest-pending-g?* #f) (set! *forest-pending-z?* #f) (forest-cursor-up!) event-result/consume]

    [(and (char? ch) (equal? ch #\q))
     (set! *forest-pending-g?* #f)
     (set! *forest-pending-z?* #f)
     (forest-close!)
     event-result/close] ; pops fg; forest-close! already popped bg

    [(and (char? ch) (equal? ch #\n)) (set! *forest-pending-g?* #f) (set! *forest-pending-z?* #f) (forest-prompt-create!) event-result/consume]
    [(and (char? ch) (equal? ch #\r)) (set! *forest-pending-g?* #f) (set! *forest-pending-z?* #f) (forest-prompt-rename!) event-result/consume]
    [(and (char? ch) (equal? ch #\d)) (set! *forest-pending-g?* #f) (set! *forest-pending-z?* #f) (forest-prompt-delete!) event-result/consume]
    [(and (char? ch) (equal? ch #\R)) (set! *forest-pending-g?* #f) (set! *forest-pending-z?* #f) (forest-refresh-all!) event-result/consume]

    [(and (char? ch) (or (equal? ch #\+) (equal? ch #\=))) (set! *forest-pending-g?* #f) (set! *forest-pending-z?* #f) (forest-wider!) event-result/consume]
    [(and (char? ch) (equal? ch #\-)) (set! *forest-pending-g?* #f) (set! *forest-pending-z?* #f) (forest-narrower!) event-result/consume]

    [else (set! *forest-pending-g?* #f) (set! *forest-pending-z?* #f) event-result/consume])) ; block unknown keys from editor while focused

(define (forest-handle-event-fg state event)
  (let ([mouse-result (forest-handle-focused-mouse-event state *forest-last-rect* event)])
    (if mouse-result
        mouse-result
        (cond
          [*forest-jump-active?* (forest-handle-event-jump state event)]
          [*forest-typing?* (forest-handle-event-typing state event)]
          [else (forest-handle-event-command state event)]))))

(define (forest-make-bg-component)
  (new-component! "forest-bg"
                  (ForestBgState)
                  forest-render-bg
                  (hash "handle_event" forest-handle-event-bg)))

(define (forest-make-fg-component)
  (new-component! "forest-fg"
                  (ForestFgState)
                  forest-render-fg
                  (hash "handle_event" forest-handle-event-fg
                        "cursor" forest-cursor-fn-fg)))

;;@doc
;; Open the file tree
(define (forest-open)
  (forest-install-hooks!)
  (cond
    [(not *forest-active*)
     (set! *forest-active* #t)
     (set! *forest-focused* #f)
     (set! *forest-cursor* 0)
     (set! *forest-window-start* 0)
     (set! *forest-query* "")
     (set! *forest-search-results* '())
     (set! *forest-typing?* #f)
     (set! *forest-pending-g?* #f)
     (set! *forest-pending-z?* #f)
     (forest-clear-jump!)
     (forest-build-tree!)
     (forest-reveal-current-file!)
     (forest-scan-files!)
     (set! *forest-focused* #t)
     (push-component! (forest-make-bg-component))
     (push-component! (forest-make-fg-component))]

    [*forest-focused*
     (forest-switch-to-editor!)]

    [else
     (set! *forest-focused* #f)
     (forest-restore-view-on-focus!)
     (set! *forest-focused* #t)
     (push-component! (forest-make-fg-component))]))
