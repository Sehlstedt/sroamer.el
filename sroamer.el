;;; sroamer.el --- Browse and search your SRoamer notes  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Sehlstedt

;; Author: Sehlstedt
;; Version: 0.2.1
;; Package-Requires: ((emacs "28.1"))
;; Keywords: outlines, hypermedia, convenience
;; URL: https://github.com/Sehlstedt/sroamer.el
;; SPDX-License-Identifier: ISC

;;; Commentary:

;; Browse the notes on your SRoamer server from Emacs.
;;
;;   M-x sroamer        the list of notes, in a panel at the bottom; type to search
;;                      (asks for server and API key the first time)
;;   M-x sroamer-find   jump to a note by name
;;
;; Notes are downloaded to a local cache, so browsing and searching is instant
;; and works offline.  Only notes that changed are downloaded again.  Editing
;; saves straight to the server, and never overwrites a change made elsewhere
;; without asking.
;;
;; Needs the `curl' program.  The API key is kept by auth-source
;; (~/.authinfo.gpg and friends), never in your init file.

;;; Code:

(require 'auth-source)
(require 'browse-url)
(require 'button)
(require 'cl-lib)
(require 'iso8601)
(require 'json)
(require 'subr-x)
(require 'url-parse)
(require 'url-util)

(declare-function markdown-mode "ext:markdown-mode")

;;;; Settings

(defgroup sroamer nil
  "Browse your SRoamer notes."
  :group 'applications
  :prefix "sroamer-")

(defcustom sroamer-server nil
  "Address of your SRoamer server, for example \"https://notes.example.com\".
\\[sroamer-connect] asks for it and saves it."
  :type '(choice (const :tag "Not set" nil) string))

(defcustom sroamer-api-key nil
  "Where the API key comes from.
nil means auth-source: the entry for the server's host with the login
\"sroamer\".  It can also be a function that returns the key."
  :type '(choice (const :tag "auth-source" nil) function))

(defcustom sroamer-cache-file (locate-user-emacs-file "sroamer-cache.eld")
  "File that holds the downloaded notes.  Only you can read it."
  :type 'file)

(defcustom sroamer-sync-interval 120
  "Seconds between syncs while an SRoamer buffer is open, or nil for never."
  :type '(choice (const :tag "Only when asked" nil) natnum))

(defcustom sroamer-list-height 0.35
  "Height of the list: a fraction of the frame, or a number of lines."
  :type '(choice (float :tag "Fraction of the frame") (natnum :tag "Lines")))

(defcustom sroamer-follow t
  "Non-nil shows the note at point above the list as you move."
  :type 'boolean)

(defcustom sroamer-ascii 'auto
  "Whether to draw lines, bullets and icons in plain ASCII.
`auto' does so in the Windows console, and for symbols that Emacs knows the
terminal can't show.  Use t if they still show as question marks, or nil if
your Windows terminal shows them fine."
  :type '(choice (const :tag "When needed" auto) (const :tag "Always" t) (const :tag "Never" nil)))

(defcustom sroamer-curl-program "curl"
  "The curl program."
  :type 'string)

(defface sroamer-title '((t :inherit outline-1 :height 1.5 :weight bold))
  "A note's title.")
(defface sroamer-heading-1 '((t :inherit outline-1 :height 1.3 :weight bold))
  "Level 1 headings.")
(defface sroamer-heading-2 '((t :inherit outline-2 :height 1.2 :weight bold))
  "Level 2 headings.")
(defface sroamer-heading-3 '((t :inherit outline-3 :height 1.1 :weight bold))
  "Headings of level 3 and deeper.")
(defface sroamer-section '((t :inherit (outline-1 highlight) :weight bold :extend t))
  "Section headers (#---- Title ----).")
(defface sroamer-folder '((t :inherit font-lock-function-name-face :weight bold))
  "Folders in the list.")
(defface sroamer-tag '((t :inherit font-lock-type-face))
  "Tags.")
(defface sroamer-label '((t :inherit font-lock-constant-face :slant italic))
  "Labels.")
(defface sroamer-code '((t :inherit (fixed-pitch font-lock-string-face)))
  "Inline code.")
(defface sroamer-code-block
  ;; With 256 colours, only greys from that palette: others can turn into bright blue.
  '((((min-colors 16777216) (background dark)) :inherit fixed-pitch :background "#262a33" :extend t)
    (((min-colors 16777216)) :inherit fixed-pitch :background "#f0f1f4" :extend t)
    (((min-colors 256) (background dark)) :inherit fixed-pitch :background "#303030" :extend t)
    (((min-colors 256)) :inherit fixed-pitch :background "#eeeeee" :extend t)
    (t :inherit fixed-pitch))
  "Code blocks.")
(defface sroamer-quote '((t :inherit font-lock-doc-face :slant italic))
  "Quotes.")
(defface sroamer-done '((t :inherit shadow :strike-through t))
  "Ticked tasks.")
(defface sroamer-link '((t :inherit link))
  "Links.")
(defface sroamer-missing-link '((t :inherit (warning link)))
  "Links to notes that don't exist.")
(defface sroamer-match '((t :inherit match))
  "Search hits.")

;;;; Symbols

(defconst sroamer--ascii
  '((?─ . "-") (?│ . "|") (?┌ . "+") (?┬ . "+") (?┐ . "+") (?├ . "+") (?┼ . "+") (?┤ . "+")
    (?└ . "+") (?┴ . "+") (?┘ . "+") (?▎ . "|") (?▏ . "|") (?• . "*") (?☐ . "[ ]") (?☑ . "[x]")
    (?▦ . "#") (?▣ . "[img]") (?▸ . "+") (?▾ . "-") (?⚠ . "!") (?… . "...") (?· . "-") (?› . ">")
    (?↑ . "Up") (?↓ . "Down"))
  "What to draw instead of symbols that the terminal can't show.")

(defun sroamer--symbols (string)
  "STRING, with the symbols this display can't show replaced by ASCII.
Without this they show as question marks in a terminal that isn't UTF-8.
For our own symbols only, never for text from a note."
  (mapconcat (lambda (c)
               (let ((ascii (alist-get c sroamer--ascii)))
                 (if (and ascii sroamer-ascii
                          (or (eq sroamer-ascii t)
                              ;; Emacs can't tell what the Windows console is able to draw.
                              (and (eq system-type 'windows-nt) (not (display-graphic-p)))
                              (not (char-displayable-p c))))
                     ascii (char-to-string c))))
             string ""))

;;;; Talking to the server

(define-error 'sroamer-error "SRoamer")
(define-error 'sroamer-offline "SRoamer is offline" 'sroamer-error)
(define-error 'sroamer-http "SRoamer" 'sroamer-error)

(defvar sroamer--key-cache nil "Cons of (SERVER . API-KEY) once looked up.")

(defun sroamer--normalize-server (text)
  "Turn TEXT, as typed, into a plain server address, or signal an error."
  (let* ((s (string-trim text))
         (s (if (string-match-p "://" s) s (concat "https://" s)))
         (u (url-generic-parse-url s)))
    (unless (and (member (url-type u) '("http" "https"))
                 (url-host u)
                 (string-match-p "\\`\\(?:[[:alnum:].-]+\\|\\[[0-9a-fA-F:]+\\]\\)\\'" (url-host u)))
      (user-error "That doesn't look like a web address"))
    (when (or (url-user u) (url-password u))
      (user-error "Leave the user name and password out of the address"))
    (concat (url-type u) "://" (url-host u)
            (if (url-portspec u) (format ":%d" (url-portspec u)) ""))))

(defun sroamer--auth-search (server &rest args)
  "The auth-source entry for SERVER.  ARGS go to `auth-source-search'."
  (let ((u (url-generic-parse-url server)))
    (car (apply #'auth-source-search :host (url-host u) :user "sroamer"
                :port (number-to-string (url-port u))
                :max 1 :require '(:secret) args))))

(defun sroamer--entry-secret (entry)
  "The API key in the auth-source ENTRY."
  (let ((s (plist-get entry :secret)))
    (if (functionp s) (funcall s) s)))

(defun sroamer--key ()
  "The API key for `sroamer-server'."
  (cond
   (sroamer-api-key (funcall sroamer-api-key))
   ((equal (car sroamer--key-cache) sroamer-server) (cdr sroamer--key-cache))
   (t (let ((key (sroamer--entry-secret (sroamer--auth-search sroamer-server))))
        (unless key (user-error "No API key for %s; run M-x sroamer-connect" sroamer-server))
        (setq sroamer--key-cache (cons sroamer-server key))
        key))))

(defun sroamer--curl-quote (s)
  "Quote S for a curl config file."
  (when (string-match-p "[\n\r\0]" s) (error "Invalid character in request"))
  (concat "\"" (replace-regexp-in-string "[\\\"]" "\\\\\\&" s) "\""))

(defun sroamer--parse-response (exit)
  "Read curl's output in the current buffer; EXIT is its exit code.
Return (ok . DATA) or (error SYMBOL . DATA) as for `signal'."
  (if (not (eql exit 0))
      (list 'error 'sroamer-offline
            (pcase exit
              (6 "server not found") (7 "could not connect") (28 "timed out")
              ((or 35 51 58 60) "the secure connection failed (certificate?)")
              (_ (format "curl exited with %s" exit))))
    (goto-char (point-max))
    (let* ((status (string-to-number (buffer-substring (line-beginning-position) (point))))
           (text (decode-coding-string
                  (buffer-substring (point-min) (max (point-min) (1- (line-beginning-position))))
                  'utf-8-unix))
           (data (ignore-errors
                   (json-parse-string text :object-type 'alist :array-type 'list
                                      :null-object nil :false-object nil))))
      (if (and (<= 200 status 299) data)
          (cons 'ok data)
        (list 'error 'sroamer-http
              (cond ((alist-get 'message data))
                    ((eql status 401) "the API key was not accepted")
                    ((<= 200 status 299) "that doesn't look like an SRoamer server")
                    (t (format "request failed (%d)" status)))
              status data)))))

(defun sroamer--request (method path body callback &optional server key)
  "Send a METHOD request to PATH with BODY (an alist or nil); return the process.
CALLBACK gets the result, see `sroamer--parse-response'.  SERVER and KEY
default to the configured ones."
  (let* ((server (or server sroamer-server))
         (key (or key (sroamer--key)))
         (file (and body (make-temp-file "sroamer-"))) ; mode 0600
         (cleanup (lambda () (when file (ignore-errors (delete-file file)))))
         (out (generate-new-buffer " *sroamer-http*" t))
         proc)
    (condition-case err
        (progn
          (with-current-buffer out (set-buffer-multibyte nil))
          (when file
            (let ((coding-system-for-write 'no-conversion))
              (write-region (encode-coding-string (json-encode body) 'utf-8 t) nil file nil 'silent)))
          (setq proc
                (make-process
                 :name "sroamer" :buffer out :noquery t
                 :connection-type 'pipe :coding 'no-conversion
                 ;; -q: no ~/.curlrc.  Redirects are not followed, so the key stays with
                 ;; this server.
                 :command (list sroamer-curl-program "-q" "--silent" "--globoff"
                                "--connect-timeout" "10" "--max-time" "30"
                                "--write-out" "\\n%{http_code}" "--config" "-")
                 :sentinel
                 (lambda (p _event)
                   (when (memq (process-status p) '(exit signal))
                     (funcall cleanup)
                     (when (buffer-live-p out)
                       (let ((result (with-current-buffer out
                                       (sroamer--parse-response
                                        (if (eq (process-status p) 'exit) (process-exit-status p) 'signal)))))
                         (kill-buffer out)
                         (funcall callback result)))))))
          ;; The key goes over stdin, so it never shows in the process list.
          (process-send-string
           proc
           (concat "url = " (sroamer--curl-quote (concat server path)) "\n"
                   "request = " method "\n"
                   "header = " (sroamer--curl-quote (concat "Authorization: Bearer " key)) "\n"
                   "header = \"Accept: application/json\"\n"
                   "user-agent = \"sroamer.el\"\n"
                   (when file
                     (concat "header = \"Content-Type: application/json\"\n"
                             "data-binary = " (sroamer--curl-quote (concat "@" file)) "\n"))))
          (process-send-eof proc)
          proc)
      (error
       (funcall cleanup)
       (when (buffer-live-p out) (kill-buffer out))
       (if (eq (car err) 'file-missing)
           (user-error "SRoamer needs the program `%s'" sroamer-curl-program)
         (signal (car err) (cdr err)))))))

(defun sroamer--call (method path &optional body server key)
  "Send METHOD, PATH and BODY like `sroamer--request', but wait.
SERVER and KEY are as there.  Return the data or signal the error."
  (let* (result
         (proc (sroamer--request method path body (lambda (r) (setq result r)) server key)))
    (unwind-protect
        (while (not result) (accept-process-output nil 0.05))
      (when (process-live-p proc) (delete-process proc)))
    (if (eq (car result) 'ok)
        (cdr result)
      (signal (cadr result) (cddr result)))))

(defun sroamer--note-path (name)
  "The API path of the note NAME."
  (concat "/api/notes/" (url-hexify-string name)))

(defun sroamer--error-text (err)
  "A readable message for the error ERR."
  (if (memq (car err) '(sroamer-http sroamer-offline))
      (format "%s: %s" (get (car err) 'error-message) (cadr err))
    (error-message-string err)))

;;;###autoload
(defun sroamer-connect ()
  "Choose the SRoamer server and API key.
Make a key in the web app under Settings > API keys.  A read-only key is
enough for browsing; editing needs a read & write key."
  (interactive)
  (let* ((server (sroamer--normalize-server
                  (read-string "SRoamer server: " (or sroamer-server "https://")))))
    (when (and (string-prefix-p "http://" server)
               (not (string-match-p "\\`http://\\(?:localhost\\|127\\.0\\.0\\.1\\|\\[::1\\]\\)\\(?::\\|\\'\\)" server))
               (not (yes-or-no-p "This address isn't encrypted; the API key and notes can be read on the way.  Continue? ")))
      (user-error "Not connected"))
    (auth-source-forget-all-cached)
    (setq sroamer--key-cache nil)
    (let* ((auth-source-creation-prompts '((secret . "SRoamer API key: ")))
           (entry (unless sroamer-api-key (sroamer--auth-search server :create t)))
           (key (if sroamer-api-key (funcall sroamer-api-key) (sroamer--entry-secret entry)))
           (save (plist-get entry :save-function)))
      (condition-case err
          (sroamer--call "GET" "/api/me" nil server key)
        (sroamer-error
         (auth-source-forget-all-cached)
         (user-error "%s%s" (sroamer--error-text err)
                     (if (and (eql (nth 2 err) 401) entry (not save))
                         " (that key was already saved in your auth-source file; remove it there and try again)"
                       ""))))
      (when save (funcall save))
      (setq sroamer--key-cache (cons server key))
      (unless (equal server sroamer-server)
        (customize-save-variable 'sroamer-server server))
      (sroamer--load-cache t)
      (message "Connected to %s" server))))

(defun sroamer--ensure-connected ()
  "Ask for the server the first time, and load the cache."
  (unless sroamer-server (sroamer-connect))
  (sroamer--load-cache))

;;;; The cache

;; name -> plist (:name :type :updated :pinned :tags :labels :content :version)
(defvar sroamer--notes (make-hash-table :test #'equal) "The downloaded notes.")
(defvar sroamer--loaded nil "The server that `sroamer--notes' was loaded for.")
(defvar sroamer--synced nil "When the last sync finished, as a float.")
(defvar sroamer--syncing nil "Non-nil while a sync is running.")
(defvar sroamer--status nil "Text about the last sync's problem, or nil.")

(defun sroamer--note (name)
  "The cached note NAME, or nil."
  (gethash name sroamer--notes))

(defun sroamer--load-cache (&optional force)
  "Read the cache file if it hasn't been read for this server, or if FORCE."
  (when (or force (not (equal sroamer--loaded sroamer-server)))
    (clrhash sroamer--notes)
    (setq sroamer--loaded sroamer-server sroamer--synced nil sroamer--status nil)
    (let ((data (ignore-errors
                  (with-temp-buffer
                    (let ((coding-system-for-read 'utf-8-emacs-unix))
                      (insert-file-contents sroamer-cache-file))
                    (read (current-buffer))))))
      (when (and (eq (car-safe data) 'sroamer-cache-1)
                 (equal (plist-get (cdr data) :server) sroamer-server))
        (dolist (n (plist-get (cdr data) :notes))
          (puthash (plist-get n :name) n sroamer--notes))))))

(defun sroamer--save-cache ()
  "Write the cache file."
  (let ((tmp (concat sroamer-cache-file ".tmp"))
        (coding-system-for-write 'utf-8-emacs-unix)
        (print-length nil) (print-level nil) (print-circle nil))
    (make-directory (file-name-directory (expand-file-name sroamer-cache-file)) t)
    (with-file-modes #o600
      (with-temp-buffer
        (prin1 (list 'sroamer-cache-1 :server sroamer--loaded
                     :notes (hash-table-values sroamer--notes))
               (current-buffer))
        (write-region nil nil tmp nil 'silent)))
    (rename-file tmp sroamer-cache-file t)))

(defun sroamer--store (data)
  "Put a note from the server, DATA, in the cache."
  (let* ((name (alist-get 'name data))
         (n (copy-sequence (or (sroamer--note name) (list :name name)))))
    (setq n (plist-put n :content (alist-get 'content data)))
    (setq n (plist-put n :version (alist-get 'version data)))
    (setq n (plist-put n :updated (alist-get 'updatedAt data)))
    (setq n (plist-put n :type (alist-get 'type data)))
    (puthash name n sroamer--notes)))

;;;; Sync

(defvar-local sroamer--name nil "The note shown or edited in this buffer.")
(defvar-local sroamer--shown nil "The cached note as it was drawn.")

(defun sroamer-sync ()
  "Download what changed on the server."
  (interactive)
  (sroamer--ensure-connected)
  (if sroamer--syncing
      (when (called-interactively-p 'interactive) (message "Already syncing"))
    (let ((server sroamer-server)
          (loud (called-interactively-p 'interactive)))
      (setq sroamer--syncing "Syncing…")
      (condition-case err
          (sroamer--request
           "GET" "/api/notes" nil
           (lambda (r)
             (if (and (eq (car r) 'ok) (assq 'notes (cdr r)) (equal server sroamer--loaded))
                 (sroamer--sync-notes (alist-get 'notes (cdr r)) server loud)
               (sroamer--sync-done
                (if (eq (car r) 'error) (sroamer--error-text (cdr r)) "Unexpected answer from the server")
                nil loud))))
        (error (setq sroamer--syncing nil)
               (signal (car err) (cdr err))))
      (sroamer--refresh-headers))))

(defun sroamer--sync-notes (list server loud)
  "Bring the cache in line with LIST, the server's list of notes.
SERVER is the one being synced; LOUD means report the result."
  (let ((seen (make-hash-table :test #'equal))
        (queue nil) (running 0) (total 0) (done 0) (changed nil) (problem nil) (stop nil))
    (dolist (item list)
      (let* ((name (alist-get 'name item))
             (old (sroamer--note name))
             (meta (list :type (alist-get 'type item) :pinned (alist-get 'pinned item)
                         :tags (alist-get 'tags item) :labels (alist-get 'labels item))))
        (puthash name t seen)
        (if (and old (plist-get old :content)
                 (equal (plist-get old :updated) (alist-get 'updatedAt item)))
            (cl-loop for (k v) on meta by #'cddr
                     unless (equal (plist-get old k) v)
                     do (setq changed t old (plist-put old k v))
                     finally (puthash name old sroamer--notes))
          (push (cons name meta) queue))))
    (dolist (name (hash-table-keys sroamer--notes))
      (unless (gethash name seen)
        (remhash name sroamer--notes)
        (setq changed t)))
    (setq queue (nreverse queue) total (length queue))
    (cl-labels
        ((finish () (sroamer--sync-done problem changed loud))
         (next ()
           (while (and queue (not stop) (< running 6))
             (let ((job (pop queue)))
               (cl-incf running)
               (condition-case err
                   (sroamer--request "GET" (sroamer--note-path (car job)) nil
                                     (lambda (r) (got job r)) server)
                 (error (cl-decf running)
                        (setq stop t problem (error-message-string err))))))
           (when (and (zerop running) (or stop (null queue))) (finish)))
         (got (job r)
           (cl-decf running)
           (cl-incf done)
           (cond
            ((not (equal server sroamer--loaded)) (setq stop t))
            ((eq (car r) 'ok)
             (sroamer--store (cdr r))
             (let ((n (sroamer--note (car job))))
               (when n
                 (cl-loop for (k v) on (cdr job) by #'cddr do (setq n (plist-put n k v)))
                 (puthash (car job) n sroamer--notes)))
             (setq changed t))
            ((eql (nth 3 r) 404)       ; deleted since the list was made
             (remhash (car job) sroamer--notes))
            (t (setq problem (sroamer--error-text (cdr r)))
               (when (or (eq (nth 1 r) 'sroamer-offline) (eql (nth 3 r) 401))
                 (setq stop t))))
           (setq sroamer--syncing (format "Syncing %d/%d…" done total))
           (when (zerop (% done 10)) (sroamer--refresh-headers))
           (next)))
      (next))))

(defun sroamer--sync-done (problem changed loud)
  "Finish a sync.  PROBLEM is an error text; CHANGED is non-nil if notes differ.
LOUD means report the result."
  (setq sroamer--syncing nil sroamer--status problem)
  (unless problem (setq sroamer--synced (float-time)))
  (when changed
    (sroamer--save-cache)
    (sroamer--refresh-buffers))
  (sroamer--refresh-headers)
  (when loud
    (message "%s" (or problem (format "SRoamer: %d notes, up to date" (hash-table-count sroamer--notes))))))

(defvar sroamer--timer nil "Timer that syncs while SRoamer buffers are open.")

(defun sroamer--tick ()
  "Sync if an SRoamer buffer is on screen; stop when none is left."
  (cond
   ((not (cl-some (lambda (b) (provided-mode-derived-p (buffer-local-value 'major-mode b)
                                                       'sroamer-list-mode 'sroamer-note-mode))
                  (buffer-list)))
    (when sroamer--timer (cancel-timer sroamer--timer))
    (setq sroamer--timer nil))
   ((cl-some (lambda (name) (get-buffer-window name 'visible)) '("*SRoamer*" "*SRoamer note*"))
    (with-demoted-errors "SRoamer: %S" (sroamer-sync)))))

(defun sroamer--auto-sync ()
  "Sync now if it was a while ago, and keep syncing."
  (when sroamer-sync-interval
    (unless sroamer--timer
      (setq sroamer--timer (run-with-timer sroamer-sync-interval sroamer-sync-interval #'sroamer--tick))))
  (when (or (null sroamer--synced) (> (- (float-time) sroamer--synced) 60))
    (sroamer-sync)))

(defun sroamer--refresh-headers ()
  "Show the current sync state."
  (force-mode-line-update t))

(defun sroamer--refresh-buffers ()
  "Redraw the list, and the open note if it changed."
  (when-let ((b (get-buffer "*SRoamer*")))
    (with-current-buffer b (when (derived-mode-p 'sroamer-list-mode) (sroamer--list-draw))))
  (when-let ((b (get-buffer "*SRoamer note*")))
    (with-current-buffer b
      (when (and (derived-mode-p 'sroamer-note-mode)
                 (not (equal sroamer--shown (sroamer--note sroamer--name))))
        (sroamer--note-draw)))))

(defun sroamer--state-text ()
  "The sync state for header lines."
  (cond (sroamer--syncing (sroamer--symbols sroamer--syncing))
        (sroamer--status (propertize (replace-regexp-in-string "%" "%%" (concat (sroamer--symbols "⚠ ") sroamer--status))
                                     'face 'warning))
        (sroamer--synced (format-time-string "synced %H:%M" sroamer--synced))
        (t "")))

;;;; Names, dates and links

(defun sroamer--base (name)
  "NAME without its folder."
  (if (string-match "/\\([^/]*\\)\\'" name) (match-string 1 name) name))

(defun sroamer--folder (name)
  "The folder of NAME, or nil."
  (and (string-match "\\`\\(.+\\)/[^/]*\\'" name) (match-string 1 name)))

(defun sroamer--ago (iso)
  "The time ISO as something short and readable."
  (let ((time (ignore-errors (encode-time (iso8601-parse iso)))))
    (if (not time) ""
      (let ((s (float-time (time-since time))))
        (cond ((< s 60) "just now")
              ((< s 3600) (format "%d min" (/ s 60)))
              ((< s 86400) (format "%d h" (/ s 3600)))
              ((< s 604800) (format "%d d" (/ s 86400)))
              (t (format-time-string "%Y-%m-%d" time)))))))

(defun sroamer--link-target (href)
  "The note name HREF points at, or nil if it isn't a link to a note."
  (unless (or (string-match-p "\\`[a-zA-Z][a-zA-Z0-9+.-]*:" href)
              (string-prefix-p "#" href)
              (string-match-p "\\.attachments/" href))
    (let ((h (replace-regexp-in-string "#.*\\'" "" href)))
      (setq h (decode-coding-string (url-unhex-string h) 'utf-8))
      (replace-regexp-in-string "\\.md\\'" "" h))))

(defun sroamer--web-url (name)
  "The web app's address for the note NAME."
  (concat sroamer-server "/n/" (url-hexify-string name)))

(defun sroamer--follow (href)
  "Open HREF: a note here, anything else in the browser."
  (let ((target (sroamer--link-target href)))
    (cond
     (target (if (sroamer--note target)
                 (sroamer-open target)
               (user-error "There is no note named \"%s\"" target)))
     ((string-match-p "\\`\\(?:https?\\|mailto\\|tel\\):" href) (browse-url href))
     ((string-match-p "\\.attachments/" href) ; needs a login, which the browser has
      (browse-url (concat sroamer-server "/api/attachments/"
                          (url-hexify-string
                           (decode-coding-string (url-unhex-string (file-name-nondirectory href)) 'utf-8)))))
     (t (user-error "Not opening this kind of link: %s" href)))))

;;;; Markdown to text

(defconst sroamer--inline-re
  (concat "\\(?1:`+\\)\\(?2:.+?\\)\\1"
          "\\|\\(?3:\\*\\*\\|__\\)\\(?4:\\*[^*]+\\*\\|.+?\\)\\3"
          "\\|\\(?5:[*_]\\)\\(?6:[^ *_]\\(?:.*?[^ *_]\\)??\\)\\5"
          "\\|~~\\(?7:.+?\\)~~"
          "\\|!\\[\\(?8:[^]]*\\)\\](\\(?9:[^) \t]+\\)\\(?:[ \t]+\"[^\"]*\"\\)?)"
          "\\|\\[\\(?10:\\(?:\\\\.\\|[^]\\\\]\\)*\\)\\](\\(?11:[^) \t]+\\)\\(?:[ \t]+\"[^\"]*\"\\)?)"
          "\\|<\\(?12:https?://[^> \t]+\\)>"
          "\\|\\(?13:https?://[^ \t<>()]*[^] \t<>().,;:!?'\"]\\)"
          "\\|\\\\\\(?14:[][\\`*_{}()#+.!|~<>-]\\)"
          "\\|#\\(?15:[[:alnum:]_][[:alnum:]_/-]*\\)")
  "Matches the inline Markdown that is drawn specially.")

(defun sroamer--link (text href)
  "TEXT as a link to HREF."
  (let* ((target (sroamer--link-target href))
         (s (copy-sequence (if (string-empty-p text) href text))))
    (add-face-text-property 0 (length s)
                            (if (and target (not (sroamer--note target))) 'sroamer-missing-link 'sroamer-link)
                            nil s)
    (add-text-properties 0 (length s)
                         (list 'button '(t) 'category 'default-button 'sroamer-href href
                               'action (lambda (b) (sroamer--follow (button-get b 'sroamer-href)))
                               'follow-link t 'help-echo (or target href))
                         s)
    s))

(defun sroamer--faced (text face)
  "Add FACE to TEXT, keeping the faces it has."
  (let ((s (copy-sequence text)))
    (add-face-text-property 0 (length s) face t s)
    s))

(defun sroamer--inline (text)
  "Turn the inline Markdown in one line, TEXT, into propertized text."
  (condition-case nil
      (sroamer--inline-1 text)
    (error text)))                      ; e.g. a line too long for the regexp matcher

(defun sroamer--inline-1 (text)
  "Do the work of `sroamer--inline' on TEXT."
  (let ((pos 0) (from 0) (out nil))
    (while (string-match sroamer--inline-re text from)
      (let* ((beg (match-beginning 0)) (end (match-end 0))
             (m (lambda (i) (match-string i text)))
             (word-before (and (> beg 0) (string-match-p "[[:alnum:]*_]" (substring text (1- beg) beg))))
             (word-after (and (< end (length text))
                              (string-match-p "[[:alnum:]*_]" (substring text end (1+ end)))))
             (new
              (save-match-data
                (cond
                 ((funcall m 2)
                  (let ((code (funcall m 2)))
                    (sroamer--faced (if (string-blank-p code) code (string-trim code)) 'sroamer-code)))
                 ((funcall m 4)
                  (unless (and (equal (funcall m 3) "__") (or word-before word-after))
                    (sroamer--faced (sroamer--inline-1 (funcall m 4)) 'bold)))
                 ((funcall m 6)
                  (unless (or word-before word-after)
                    (sroamer--faced (sroamer--inline-1 (funcall m 6)) 'italic)))
                 ((funcall m 7) (sroamer--faced (sroamer--inline-1 (funcall m 7)) '(:strike-through t)))
                 ((funcall m 9)
                  (let ((alt (funcall m 8)) (src (funcall m 9)))
                    (sroamer--link (concat (sroamer--symbols "▣ ") (if (string-empty-p alt) "image" alt)) src)))
                 ((funcall m 11)
                  (let ((label (funcall m 10)) (href (funcall m 11)))
                    (sroamer--link (sroamer--inline-1 label) href)))
                 ((funcall m 12) (sroamer--link (funcall m 12) (funcall m 12)))
                 ((funcall m 13) (sroamer--link (funcall m 13) (funcall m 13)))
                 ((funcall m 14))
                 ((funcall m 15)
                  (when (and (or (= beg 0) (string-match-p "[ \t(]" (substring text (1- beg) beg)))
                             (string-match-p "[[:alpha:]]" (funcall m 15)))
                    (let ((tag (concat "#" (funcall m 15))))
                      (propertize tag 'face 'sroamer-tag 'button '(t) 'category 'default-button
                                  'follow-link t 'help-echo "Show notes with this tag"
                                  'action (lambda (_) (sroamer--open-list tag))))))))))
        (if (not new)
            (setq from (1+ beg))        ; not markup after all
          (push (substring text pos beg) out)
          (push new out)
          (setq pos end from end))))
    (push (substring text pos) out)
    (apply #'concat (nreverse out))))

(defun sroamer--split-row (line)
  "The cells of the Markdown table row LINE."
  (let* ((s (string-trim line))
         (s (string-remove-prefix "|" s))
         (s (if (string-match-p "[^\\]|\\'" s) (substring s 0 -1) s)))
    (mapcar (lambda (c) (string-trim (replace-regexp-in-string "\0" "|" c)))
            (split-string (replace-regexp-in-string "\\\\|" "\0" s) "|"))))

(defun sroamer--insert-table (rows aligns)
  "Insert a table.  ROWS are lists of cells, the first the header.
ALIGNS has `right', `center' or nil per column."
  (let* ((cols (apply #'max (mapcar #'length rows)))
         (rows (mapcar (lambda (r)
                         (cl-loop for i below cols collect (sroamer--inline (or (nth i r) ""))))
                       rows))
         (widths (cl-loop for i below cols
                          collect (apply #'max 1 (mapcar (lambda (r) (string-width (nth i r))) rows))))
         (rule (lambda (l m r)
                 (insert (propertize (concat (sroamer--symbols l) (mapconcat (lambda (w) (make-string (+ w 2) (string-to-char (sroamer--symbols "─")))) widths (sroamer--symbols m))
                                             (sroamer--symbols r))
                                     'face 'shadow)
                         "\n")))
         (bar (propertize (sroamer--symbols "│") 'face 'shadow))
         (start (point)))
    (funcall rule "┌" "┬" "┐")
    (cl-loop
     for row in rows for first = t then nil
     do (insert bar)
     do (cl-loop for cell in row for w in widths for i from 0
                 for gap = (- w (string-width cell))
                 for left = (pcase (nth i aligns) ('right gap) ('center (/ gap 2)) (_ 0))
                 do (insert " " (make-string left ?\s) (if first (sroamer--faced cell 'bold) cell)
                            (make-string (- gap left) ?\s) " " bar))
     do (insert "\n")
     when first do (funcall rule "├" "┼" "┤"))
    (funcall rule "└" "┴" "┘")
    (add-face-text-property start (point) 'fixed-pitch t)))

(defun sroamer--body (content)
  "CONTENT without its front matter."
  (if (and (string-prefix-p "---" content)
           (string-match "\n---[ \t]*\r?\\(?:\n\\|\\'\\)" content 3))
      (substring content (match-end 0))
    content))

(defun sroamer--gap ()
  "Leave an empty line above what comes next, except at the top of a note."
  (unless (or (bobp) (looking-back "\n\n" (max (point-min) (- (point) 2))))
    (insert "\n")))

(defun sroamer--insert-markdown (content)
  "Insert the note text CONTENT, formatted."
  (let* ((lines (split-string (replace-regexp-in-string "\r$" "" (sroamer--body content)) "\n"))
         (delim "\\`[ \t]*|?[ \t]*:?-+:?[ \t]*\\(?:|[ \t]*:?-+:?[ \t]*\\)*|?[ \t]*\\'"))
    (while lines
      (let ((line (pop lines)))
        (cond
         ;; code block
         ((string-match "\\`[ \t]*\\(```+\\|~~~+\\)[ \t]*\\([^ \t`]*\\)" line)
          (let ((fence (match-string 1 line)) (lang (match-string 2 line)) (start (point)))
            (unless (string-empty-p lang)
              (insert (propertize (concat " " lang "\n") 'face 'shadow)))
            (while (and lines (not (string-match-p
                                    (concat "\\`[ \t]*" fence (substring fence 0 1) "*[ \t]*\\'")
                                    (car lines))))
              (insert "  " (pop lines) "\n"))
            (pop lines)
            (add-face-text-property start (point) 'sroamer-code-block t)))
         ;; section header: #---- Title ----
         ((string-match "\\`#---+[ \t]*\\(.*?\\)[ \t]*-*[ \t]*\\'" line)
          (let ((title (match-string 1 line)))
            (sroamer--gap)
            (unless (string-empty-p title)
              (insert (propertize (concat " " title "\n")
                                  'face 'sroamer-section 'sroamer-heading t)))))
         ;; heading
         ((string-match "\\`\\(#\\{1,6\\}\\)[ \t]+\\(.*?\\)[ \t]*#*[ \t]*\\'" line)
          (let ((level (length (match-string 1 line))) (text (match-string 2 line)))
            ;; Terminals have one text size, so the space is what sets headings apart.
            (sroamer--gap)
            (insert (propertize (sroamer--faced (sroamer--inline text)
                                                (pcase level (1 'sroamer-heading-1) (2 'sroamer-heading-2)
                                                       (_ 'sroamer-heading-3)))
                                'sroamer-heading t)
                    "\n")))
         ;; rule
         ((string-match-p "\\`[ ]\\{0,3\\}\\(?:\\(?:-[ \t]*\\)\\{3,\\}\\|\\(?:\\*[ \t]*\\)\\{3,\\}\\|\\(?:_[ \t]*\\)\\{3,\\}\\)\\'" line)
          (insert (propertize (sroamer--symbols (make-string 40 ?─)) 'face 'shadow) "\n"))
         ;; quote
         ((string-match "\\`[ \t]*>[ \t]?\\(.*\\)\\'" line)
          (let ((bar (propertize (sroamer--symbols "▎ ") 'face 'shadow)))
            (insert (propertize (concat bar (sroamer--faced (sroamer--inline (match-string 1 line)) 'sroamer-quote))
                                'wrap-prefix bar)
                    "\n")))
         ;; list item
         ((string-match "\\`\\([ \t]*\\)\\([-*+]\\|[0-9]+[.)]\\)[ \t]+\\(?:\\[\\([ xX]\\)\\][ \t]+\\)?\\(.*\\)\\'" line)
          (let* ((indent (replace-regexp-in-string "\t" "    " (match-string 1 line)))
                 (bullet (match-string 2 line)) (box (match-string 3 line)) (text (match-string 4 line))
                 (done (and box (not (equal box " "))))
                 (mark (sroamer--symbols
                        (cond (done "☑") (box "☐") ((string-match-p "[0-9]" bullet) bullet) (t "•"))))
                 (lead (concat indent (propertize mark 'face (if done 'success 'font-lock-keyword-face)) " "))
                 (text (sroamer--inline text)))
            (insert (propertize (concat lead (if done (sroamer--faced text 'sroamer-done) text))
                                'wrap-prefix (make-string (string-width lead) ?\s))
                    "\n")))
         ;; table
         ((and lines (string-search "|" line) (string-search "-" (car lines))
               (string-match-p delim (car lines))
               (= (length (sroamer--split-row line)) (length (sroamer--split-row (car lines)))))
          (let ((aligns (mapcar (lambda (c) (cond ((string-match-p "\\`:.*:\\'" c) 'center)
                                                  ((string-suffix-p ":" c) 'right)))
                                (sroamer--split-row (pop lines))))
                (rows (list (sroamer--split-row line))))
            (while (and lines (string-search "|" (car lines)))
              (push (sroamer--split-row (pop lines)) rows))
            (sroamer--insert-table (nreverse rows) aligns)))
         (t (insert (sroamer--inline line) "\n")))))))

;;;; The list

(defvar-local sroamer--query "" "What the list is searched for.")
(defvar-local sroamer--closed nil "Folders that are folded in the list.")
(defvar-local sroamer--recent nil "Non-nil sorts the list by time, without folders.")
(defvar sroamer--before nil
  "What a preview replaced, as (WINDOW BUFFER START POINT), to put back on cancel.")

(defun sroamer--icon (note)
  "A symbol for NOTE's type."
  (sroamer--symbols (pcase (plist-get note :type) ("list" "☑") ("sheet" "▦") (_ "•"))))

(defun sroamer--sorted (notes &optional recent)
  "NOTES by name, or newest first if RECENT."
  (sort (copy-sequence notes)
        (if recent
            (lambda (a b) (string> (or (plist-get a :updated) "") (or (plist-get b :updated) "")))
          (lambda (a b) (string-version-lessp (downcase (plist-get a :name)) (downcase (plist-get b :name)))))))

(defun sroamer--search (query)
  "Notes that match QUERY as (NOTE . SNIPPET), hits in the name first.
Every word must occur in the name, the labels or the text; #tag must be one
of the tags."
  (let ((words (split-string (downcase query))) names texts)
    (dolist (note (sroamer--sorted (hash-table-values sroamer--notes)))
      (let* ((head (downcase (string-join (cons (plist-get note :name) (plist-get note :labels)) "\n")))
             (body (sroamer--body (or (plist-get note :content) "")))
             (low (downcase body))
             (in-head t) (at nil))
        (when (cl-every
               (lambda (w)
                 (if (string-match "\\`#\\(.+\\)" w)
                     (let ((tag (match-string 1 w)))
                       (cl-some (lambda (x) (or (equal x tag) (string-prefix-p (concat tag "/") x)))
                                (plist-get note :tags)))
                   (or (string-search w head)
                       (when-let ((i (string-search w low)))
                         (setq in-head nil at (or at i))
                         t))))
               words)
          (if in-head
              (push (cons note nil) names)
            ;; the line with the hit; `downcase' can change lengths, so stay inside the text
            (let* ((at (min at (length body)))
                   (beg (or (cl-position ?\n body :end at :from-end t) -1))
                   (beg (max (1+ beg) (- at 40)))
                   (end (min (or (cl-position ?\n body :start at) (length body)) (+ at 90))))
              (push (cons note (string-trim (substring body beg end))) texts))))))
    (append (nreverse names) (nreverse texts))))

(defun sroamer--highlight (start end)
  "Highlight the words of the search between START and END."
  (dolist (w (split-string sroamer--query))
    (unless (string-prefix-p "#" w)
      (save-excursion
        (goto-char start)
        (let ((case-fold-search t))
          (while (search-forward w end t)
            (add-face-text-property (match-beginning 0) (match-end 0) 'sroamer-match)))))))

(defun sroamer--insert-note-line (note depth title &optional snippet)
  "Insert a list line for NOTE at DEPTH as TITLE, and maybe a SNIPPET."
  (let ((start (point))
        (extra (string-join
                (append (mapcar (lambda (l) (propertize l 'face 'sroamer-label)) (plist-get note :labels))
                        (mapcar (lambda (x) (propertize (concat "#" x) 'face 'sroamer-tag)) (plist-get note :tags)))
                " ")))
    (insert (make-string (+ 1 (* 2 depth)) ?\s)
            (propertize (sroamer--icon note) 'face 'shadow) " " title)
    (sroamer--highlight start (point))
    (unless (string-empty-p extra) (insert "  " extra))
    (let ((time (sroamer--ago (plist-get note :updated))))
      (insert (propertize " " 'display `(space :align-to (- right ,(+ 2 (length time)))))
              (propertize time 'face 'shadow)))
    (when (and snippet (not (string-empty-p snippet)))
      (let ((s (point)))
        (insert "\n     " (propertize snippet 'face 'shadow))
        (sroamer--highlight s (point))))
    (insert "\n")
    (add-text-properties start (point) (list 'sroamer-note (plist-get note :name) 'mouse-face 'highlight))))

(defun sroamer--insert-heading (text)
  "Insert the list heading TEXT."
  (insert (propertize text 'face 'bold) "\n"))

(defun sroamer--insert-folder (folder tree depth)
  "Insert FOLDER (nil for the top) and what is in it, from TREE, at DEPTH.
TREE maps a folder to (SUBFOLDERS . NOTES)."
  (let* ((node (gethash folder tree))
         (closed (and folder (member folder sroamer--closed))))
    (when folder
      (insert (propertize (concat (make-string (1+ (* 2 (1- depth))) ?\s) (sroamer--symbols (if closed "▸ " "▾ "))
                                  (propertize (sroamer--base folder) 'face 'sroamer-folder)
                                  (propertize (format "  %d" (sroamer--count folder tree)) 'face 'shadow)
                                  "\n")
                          'sroamer-folder folder 'mouse-face 'highlight)))
    (unless closed
      (dolist (sub (sort (copy-sequence (car node)) #'string-version-lessp))
        (sroamer--insert-folder sub tree (1+ depth)))
      (dolist (n (sroamer--sorted (cdr node)))
        (sroamer--insert-note-line n depth (sroamer--base (plist-get n :name)))))))

(defun sroamer--count (folder tree)
  "How many notes are in FOLDER and below, in TREE."
  (let ((node (gethash folder tree)))
    (apply #'+ (length (cdr node)) (mapcar (lambda (f) (sroamer--count f tree)) (car node)))))

(defun sroamer--tree (notes)
  "A hash table from each folder of NOTES to (SUBFOLDERS . NOTES)."
  (let ((tree (make-hash-table :test #'equal)))
    (puthash nil (list nil) tree)
    (cl-labels ((ensure (folder)
                  (or (gethash folder tree)
                      (let ((parent (ensure (sroamer--folder folder))))
                        (push folder (car parent))
                        (puthash folder (list nil) tree)))))
      (dolist (n notes)
        (push n (cdr (ensure (sroamer--folder (plist-get n :name)))))))
    tree))

(defun sroamer--list-draw (&optional top)
  "Draw the list again, staying on the same line, or on the first if TOP."
  (let* ((inhibit-read-only t)
         (note (and (not top) (get-text-property (point) 'sroamer-note)))
         (folder (and (not top) (get-text-property (point) 'sroamer-folder)))
         (line (if top 1 (line-number-at-pos)))
         (notes (hash-table-values sroamer--notes)))
    (erase-buffer)
    (cond
     ((null notes)
      (insert "\n  " (if sroamer--status "Nothing downloaded yet." (sroamer--symbols "Getting your notes…")) "\n"))
     ((not (string-empty-p sroamer--query))
      (let ((hits (sroamer--search sroamer--query)))
        (if (not hits)
            (insert "\n  No notes match.\n")
          (pcase-dolist (`(,n . ,snippet) hits)
            (sroamer--insert-note-line n 0 (plist-get n :name) snippet)))))
     (sroamer--recent
      (dolist (n (sroamer--sorted notes t)) (sroamer--insert-note-line n 0 (plist-get n :name))))
     (t
      (when-let ((pinned (cl-remove-if-not (lambda (n) (plist-get n :pinned)) notes)))
        (sroamer--insert-heading "Pinned")
        (dolist (n (sroamer--sorted pinned)) (sroamer--insert-note-line n 0 (plist-get n :name)))
        (insert "\n")
        (sroamer--insert-heading "Notes"))
      (sroamer--insert-folder nil (sroamer--tree notes) 0)))
    ;; Back to the same note; a pinned one is listed twice, so take the nearest line.
    (let ((best nil))
      (when (or note folder)
        (goto-char (point-min))
        (while (not (eobp))
          (when (if note (equal note (get-text-property (point) 'sroamer-note))
                  (equal folder (get-text-property (point) 'sroamer-folder)))
            (when (or (null best) (< (abs (- (line-number-at-pos) line)) (abs (- (line-number-at-pos best) line))))
              (setq best (point))))
          (goto-char (next-single-property-change
                      (point) (if note 'sroamer-note 'sroamer-folder) nil (point-max)))))
      (goto-char (point-min))
      (if best (goto-char best) (forward-line (1- line)))
      (unless (get-text-property (point) 'sroamer-note)
        (unless best (goto-char (point-min)) (sroamer--move 1 t))))
    (set-buffer-modified-p nil)
    (dolist (w (get-buffer-window-list nil nil t)) (set-window-point w (point)))))

(defun sroamer--move (n &optional here)
  "Go to the Nth next note or folder line.  With HERE, this line counts too."
  (let ((step (if (< n 0) -1 1)) (start (point)) found)
    (beginning-of-line)
    (dotimes (_ (abs n))
      (setq found nil)
      (unless (and here (sroamer--item-p))
        (while (and (not found) (zerop (forward-line step)) (not (eobp)))
          (setq found (sroamer--item-p)))
        (unless found (goto-char start)))
      (setq start (point)))))

(defun sroamer--item-p ()
  "Non-nil on the first line of a note or folder."
  (cl-some (lambda (prop)
             (let ((v (get-text-property (point) prop)))
               (and v (or (bobp) (not (equal v (get-text-property (1- (point)) prop)))))))
           '(sroamer-note sroamer-folder)))

(defun sroamer-next (&optional n)
  "Go to the next (or Nth next) line."
  (interactive "p" sroamer-list-mode)
  (sroamer--move (or n 1))
  (when sroamer-follow (sroamer--preview)))

(defun sroamer-previous (&optional n)
  "Go to the previous (or Nth previous) line."
  (interactive "p" sroamer-list-mode)
  (sroamer-next (- (or n 1))))

(defun sroamer--main-window ()
  "The window for notes: this one, or the last used one if this is a side window."
  (if (not (window-parameter nil 'window-side))
      (selected-window)
    (let ((windows (cl-remove-if (lambda (w) (window-parameter w 'window-side))
                                 (window-list nil 'no-minibuffer))))
      (car (sort windows (lambda (a b) (> (window-use-time a) (window-use-time b))))))))

(defun sroamer--preview ()
  "Show the note at point above the list, staying in the list."
  (when-let ((name (get-text-property (point) 'sroamer-note))
             (window (sroamer--main-window)))
    (unless (or sroamer--before (eq window (selected-window)))
      (setq sroamer--before (list window (window-buffer window) (window-start window) (window-point window))))
    (unless (eq window (selected-window))
      (let ((buffer (sroamer--note-buffer name)))
        (with-selected-window window (pop-to-buffer-same-window buffer t))))))

(defun sroamer-preview ()
  "Show the note at point above the list; again to scroll it."
  (interactive nil sroamer-list-mode)
  (let* ((name (get-text-property (point) 'sroamer-note))
         (buffer (get-buffer "*SRoamer note*"))
         (window (and buffer (get-buffer-window buffer))))
    (if (and window name (equal name (buffer-local-value 'sroamer--name buffer)))
        (with-selected-window window
          (condition-case nil (scroll-up) (end-of-buffer (goto-char (point-min)))))
      (sroamer--preview))))

(defun sroamer-toggle-follow ()
  "Turn on or off showing each note as you move through the list."
  (interactive nil sroamer-list-mode)
  (setq sroamer-follow (not sroamer-follow))
  (when sroamer-follow (sroamer--preview))
  (message "Notes %s shown as you move" (if sroamer-follow "are" "are not")))

(defun sroamer--leave-list ()
  "Close the list, if this is it, and select the window for notes."
  (when (derived-mode-p 'sroamer-list-mode)
    (let ((main (sroamer--main-window)))
      (setq sroamer--before nil)
      (when (window-parameter nil 'window-side) (delete-window))
      (when (window-live-p main) (select-window main)))))

(defun sroamer-close ()
  "Close the list, and put back what a preview replaced."
  (interactive nil sroamer-list-mode)
  (let ((before sroamer--before))
    (if (window-parameter nil 'window-side)
        (sroamer--leave-list)
      (setq sroamer--before nil)
      (quit-window))
    (pcase before
      ((and `(,window ,buffer ,start ,point)
            (guard (and (window-live-p window) (buffer-live-p buffer))))
       (unless (eq (window-buffer window) buffer) (set-window-buffer window buffer))
       (set-window-start window start t)
       (set-window-point window point)))))

(defun sroamer-toggle-folder ()
  "Fold or unfold the folder at point, or the one the note is in."
  (interactive nil sroamer-list-mode)
  (let ((folder (or (get-text-property (point) 'sroamer-folder)
                    (when-let ((name (get-text-property (point) 'sroamer-note)))
                      (sroamer--folder name)))))
    (when (and folder (string-empty-p sroamer--query) (not sroamer--recent))
      (setq sroamer--closed (if (member folder sroamer--closed)
                                (delete folder sroamer--closed)
                              (cons folder sroamer--closed)))
      (sroamer--list-draw)
      (goto-char (point-min))
      (while (and (not (equal folder (get-text-property (point) 'sroamer-folder)))
                  (zerop (forward-line 1))
                  (not (eobp)))))))

(defun sroamer-visit ()
  "Open the note at point, or fold the folder."
  (interactive nil sroamer-list-mode)
  (if-let ((name (get-text-property (point) 'sroamer-note)))
      (progn (sroamer--leave-list) (sroamer-open name))
    (sroamer-toggle-folder)))

(defun sroamer-visit-mouse (event)
  "Open what was clicked in EVENT."
  (interactive "e" sroamer-list-mode)
  (mouse-set-point event)
  (sroamer-visit))

(defun sroamer-toggle-sort ()
  "Switch between folders and most recently changed first."
  (interactive nil sroamer-list-mode)
  (setq sroamer--recent (not sroamer--recent))
  (sroamer--list-draw)
  (message (if sroamer--recent "Newest first" "By folder")))

(defun sroamer--set-query (query)
  "Search the list for QUERY; empty shows everything."
  (setq sroamer--query query)
  (sroamer--list-draw t))

(defun sroamer-type (n)
  "Add the typed character, N times, to the search."
  (interactive "p" sroamer-list-mode)
  (let ((char (if (characterp last-command-event) last-command-event
                (event-basic-type last-command-event))))
    ;; No leading space: it would match nothing you can see.
    (unless (or (not (characterp char)) (and (eq char ?\s) (string-empty-p sroamer--query)))
      (sroamer--set-query (concat sroamer--query (make-string n char))))))

(defun sroamer-yank ()
  "Add the last killed text to the search."
  (interactive nil sroamer-list-mode)
  (sroamer--set-query
   (concat sroamer--query
           (car (split-string (substring-no-properties (current-kill 0)) "[\n\r]+" t)))))

(defun sroamer-delete-char ()
  "Delete the last character of the search."
  (interactive nil sroamer-list-mode)
  (unless (string-empty-p sroamer--query)
    (sroamer--set-query (substring sroamer--query 0 -1))))

(defun sroamer-delete-word ()
  "Delete the last word of the search."
  (interactive nil sroamer-list-mode)
  (sroamer--set-query (if (string-match "[^ ]+ *\\'" sroamer--query)
                           (substring sroamer--query 0 (match-beginning 0))
                         "")))

(defun sroamer-clear ()
  "Clear the search, or close the list if there is none."
  (interactive nil sroamer-list-mode)
  (if (string-empty-p sroamer--query)
      (sroamer-close)
    (sroamer--set-query "")))

(defvar sroamer-list-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map [remap self-insert-command] #'sroamer-type)
    (pcase-dolist (`(,key . ,command)
                   '(("<down>" . sroamer-next) ("C-n" . sroamer-next)
                     ("<up>" . sroamer-previous) ("C-p" . sroamer-previous)
                     ("RET" . sroamer-visit) ("<mouse-2>" . sroamer-visit-mouse)
                     ("C-o" . sroamer-preview) ("TAB" . sroamer-toggle-folder)
                     ("DEL" . sroamer-delete-char) ("M-DEL" . sroamer-delete-word)
                     ("C-<backspace>" . sroamer-delete-word) ("C-y" . sroamer-yank)
                     ("C-g" . sroamer-clear) ("<escape>" . sroamer-close)
                     ("C-c C-q" . sroamer-close) ("C-c C-e" . sroamer-edit) ("C-c C-o" . sroamer-browse)
                     ("C-c C-s" . sroamer-toggle-sort) ("C-c C-f" . sroamer-toggle-follow)
                     ("C-c C-r" . sroamer-sync)))
      (define-key map (kbd key) command))
    (define-key map [follow-link] 'mouse-face)
    map)
  "Keys in the list of notes.  Everything else you type searches.")

(define-derived-mode sroamer-list-mode nil "SRoamer"
  "The list of SRoamer notes.  Type to search it.

\\{sroamer-list-mode-map}"
  (setq buffer-read-only t
        truncate-lines t
        header-line-format
        '((:eval (concat " Search: "
                         (propertize (string-replace "%" "%%" sroamer--query) 'face 'sroamer-match)
                         (sroamer--symbols "▏")
                         (when (string-empty-p sroamer--query)
                           "type a word or #tag")
                         (sroamer--symbols (format "   %d notes · " (hash-table-count sroamer--notes)))
                         (sroamer--state-text)
                         (sroamer--symbols "   ↑/↓ browse  RET open  C-g close")))))
  (hl-line-mode 1))

;; Typing must reach the list, and the reading keys the note, for Evil users too.
(declare-function evil-set-initial-state "ext:evil-core")
(with-eval-after-load 'evil
  (evil-set-initial-state 'sroamer-list-mode 'emacs)
  (evil-set-initial-state 'sroamer-note-mode 'emacs))

(defun sroamer--open-list (query)
  "Open the list at the bottom of the frame, searched for QUERY."
  (sroamer--ensure-connected)
  (let ((buffer (get-buffer-create "*SRoamer*")))
    (with-current-buffer buffer
      (unless (derived-mode-p 'sroamer-list-mode) (sroamer-list-mode))
      (sroamer--set-query query))
    (unless (get-buffer-window buffer) (setq sroamer--before nil))
    (pop-to-buffer buffer `((display-buffer-reuse-window display-buffer-in-side-window)
                            (side . bottom)
                            (window-height . ,sroamer-list-height)))
    (sroamer--auto-sync)))

;;;###autoload
(defun sroamer ()
  "Browse your SRoamer notes in a panel at the bottom.  Type to search."
  (interactive)
  (sroamer--open-list ""))

;;;; Reading a note

(defvar-local sroamer--back nil "Notes shown earlier, as (NAME . POINT).")

(defun sroamer--drop-title (content title)
  "CONTENT without a first heading that only repeats TITLE."
  (let ((body (sroamer--body content)))
    (if (string-match (concat "\\`[ \t\r\n]*#[ \t]+" (regexp-quote title)
                              "[ \t\r]*\\(?:\n[ \t\r\n]*\\|\\'\\)")
                      body)
        (substring body (match-end 0))
      body)))

(defun sroamer--note-draw ()
  "Draw the note `sroamer--name' again."
  (let* ((inhibit-read-only t)
         (note (sroamer--note sroamer--name))
         (places (mapcar (lambda (w) (list w (window-start w) (window-point w)))
                         (get-buffer-window-list nil nil t)))
         (pos (point)))
    (setq sroamer--shown note)
    (erase-buffer)
    (if (not note)
        (insert "\n  This note no longer exists.\n")
      (insert (propertize (sroamer--base sroamer--name) 'face 'sroamer-title) "\n")
      (insert (propertize
               (string-join
                (delq nil (list (sroamer--folder sroamer--name)
                                (sroamer--ago (plist-get note :updated))
                                (and (plist-get note :pinned) "pinned")
                                (and (plist-get note :labels) (string-join (plist-get note :labels) ", "))))
                (sroamer--symbols " · "))
               'face 'shadow)
              "\n\n")
      (sroamer--insert-markdown
       (sroamer--drop-title (or (plist-get note :content) "") (sroamer--base sroamer--name))))
    (goto-char (min pos (point-max)))
    (pcase-dolist (`(,w ,start ,point) places)
      (set-window-start w (min start (point-max)) t)
      (set-window-point w (min point (point-max))))
    (set-buffer-modified-p nil)))

(defun sroamer--note-buffer (name)
  "The note buffer, showing NAME."
  (with-current-buffer (get-buffer-create "*SRoamer note*")
    (unless (derived-mode-p 'sroamer-note-mode) (sroamer-note-mode))
    (unless (equal name sroamer--name)
      (when sroamer--name (push (cons sroamer--name (point)) sroamer--back))
      (setq sroamer--name name)
      (sroamer--note-goto-top))
    (current-buffer)))

(defun sroamer--note-goto-top ()
  "Draw the current note from the top."
  (sroamer--note-draw)
  (goto-char (point-min))
  (dolist (w (get-buffer-window-list nil nil t))
    (set-window-start w (point-min))
    (set-window-point w (point-min))))

(defun sroamer-open (name)
  "Show the note NAME."
  (unless (sroamer--note name) (user-error "There is no note named \"%s\"" name))
  (let ((buffer (sroamer--note-buffer name)))
    (select-window (or (get-buffer-window buffer) (sroamer--main-window)))
    (pop-to-buffer-same-window buffer)))

(defun sroamer--read-note ()
  "Ask for a note, newest first."
  (let* ((names (mapcar (lambda (n) (plist-get n :name))
                        (sroamer--sorted (hash-table-values sroamer--notes) t)))
         (annotate (lambda (name)
                     (let ((n (sroamer--note name)))
                       (concat "  " (propertize (string-join
                                                 (append (list (sroamer--ago (plist-get n :updated)))
                                                         (mapcar (lambda (x) (concat "#" x)) (plist-get n :tags)))
                                                 " ")
                                                'face 'completions-annotations))))))
    (unless names (user-error "No notes downloaded yet"))
    (completing-read "Note: "
                     (lambda (string pred action)
                       (if (eq action 'metadata)
                           `(metadata (category . sroamer-note) (display-sort-function . identity)
                                      (annotation-function . ,annotate))
                         (complete-with-action action names string pred)))
                     nil t)))

;;;###autoload
(defun sroamer-find (name)
  "Jump to the note NAME."
  (interactive (progn (sroamer--ensure-connected)
                      (sroamer--auto-sync)
                      (when (zerop (hash-table-count sroamer--notes))
                        (message "Getting your notes…")
                        (while sroamer--syncing (accept-process-output nil 0.1))
                        (when sroamer--status (user-error "%s" sroamer--status)))
                      (list (sroamer--read-note))))
  (sroamer-open name))

(defun sroamer-back ()
  "Go back to the note shown before this one."
  (interactive nil sroamer-note-mode)
  (let ((prev (pop sroamer--back)))
    (unless prev (user-error "No earlier note"))
    (setq sroamer--name (car prev))
    (sroamer--note-draw)
    (goto-char (min (cdr prev) (point-max)))))

(defun sroamer--step (n)
  "Show the Nth next note of the list."
  (let ((list (get-buffer "*SRoamer*")) (name sroamer--name) target)
    (unless list (user-error "Open the list first (M-x sroamer)"))
    (with-current-buffer list
      ;; The list may still be on another note, if this one was opened through a link.
      (unless (equal name (get-text-property (point) 'sroamer-note))
        (goto-char (point-min))
        (while (and (not (eobp)) (not (equal name (get-text-property (point) 'sroamer-note))))
          (forward-line 1))
        (when (eobp) (goto-char (point-min))))
      (let ((start (point)) (last nil))
        (while (and (not target) (not (eql last (point))))
          (setq last (point))
          (sroamer--move n)
          (setq target (get-text-property (point) 'sroamer-note))
          (when (or (equal target name) (eql last (point))) (setq target nil)))
        (unless target (goto-char start)))
      (dolist (w (get-buffer-window-list nil nil t)) (set-window-point w (point))))
    (if (not target)
        (user-error "No more notes")
      (sroamer--note-buffer target))))

(defun sroamer-next-note ()
  "Show the next note in the list."
  (interactive nil sroamer-note-mode)
  (sroamer--step 1))

(defun sroamer-previous-note ()
  "Show the previous note in the list."
  (interactive nil sroamer-note-mode)
  (sroamer--step -1))

(defun sroamer-browse ()
  "Open the note in the web app."
  (interactive nil sroamer-list-mode sroamer-note-mode)
  (browse-url (sroamer--web-url (sroamer--current))))

(defun sroamer--current ()
  "The note this buffer or line is about."
  (or sroamer--name (get-text-property (point) 'sroamer-note) (user-error "No note here")))

(defun sroamer--imenu ()
  "The note's headings, for imenu."
  (let (out)
    (save-excursion
      (goto-char (point-min))
      (while (not (eobp))
        (when (get-text-property (point) 'sroamer-heading)
          (push (cons (string-trim (buffer-substring-no-properties (point) (line-end-position))) (point)) out))
        (forward-line 1)))
    (nreverse out)))

(defvar sroamer-note-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map (make-composed-keymap button-buffer-map special-mode-map))
    (pcase-dolist (`(,key . ,command)
                   '(("n" . sroamer-next-note) ("p" . sroamer-previous-note) ("l" . sroamer-back)
                     ("e" . sroamer-edit) ("b" . sroamer-browse) ("g" . sroamer-sync)
                     ("/" . sroamer) ("s" . sroamer) ("f" . sroamer-find)
                     ("i" . imenu) ("L" . sroamer) ("?" . describe-mode)))
      (define-key map (kbd key) command))
    map)
  "Keys while reading a note.")

(define-derived-mode sroamer-note-mode special-mode "SRoamer-Note"
  "An SRoamer note, for reading.

\\{sroamer-note-mode-map}"
  (setq imenu-create-index-function #'sroamer--imenu
        header-line-format
        '((:eval (concat " " (string-replace "%" "%%" (string-replace "/" (sroamer--symbols " › ") (or sroamer--name "")))
                         "  " (sroamer--state-text)
                         "   n/p next/previous  l back  e edit  / list  ? keys"))))
  (visual-line-mode 1))

;;;; Editing a note

(defvar-local sroamer--base-version nil "The server's version that the edited text started from.")

(defvar sroamer-edit-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-c") #'sroamer-edit-finish)
    (define-key map (kbd "C-c C-k") #'sroamer-edit-cancel)
    map)
  "Keys while editing a note.")

(define-minor-mode sroamer-edit-mode
  "Edit an SRoamer note as Markdown.
\\<sroamer-edit-mode-map>\\[save-buffer] saves to the server, \
\\[sroamer-edit-finish] saves and closes, \\[sroamer-edit-cancel] discards."
  :lighter " SRoamer-Edit"
  (when sroamer-edit-mode
    (setq buffer-offer-save t
          header-line-format
          (substitute-command-keys
           "\\<sroamer-edit-mode-map> Editing.  \\[save-buffer] save, \\[sroamer-edit-finish] save and close, \\[sroamer-edit-cancel] discard"))
    (add-hook 'write-contents-functions #'sroamer--edit-save nil t)
    (add-hook 'kill-buffer-query-functions #'sroamer--edit-kill-p nil t)))

(defun sroamer--edit-kill-p ()
  "Ask before throwing away unsaved changes."
  (or (not (buffer-modified-p))
      (yes-or-no-p "This note has unsaved changes.  Throw them away? ")))

(defun sroamer-edit ()
  "Edit the current note as Markdown."
  (interactive nil sroamer-list-mode sroamer-note-mode)
  (let* ((name (sroamer--current))
         (buffer (get-buffer (format "*SRoamer edit: %s*" name))))
    (when (and (equal (plist-get (sroamer--note name) :type) "sheet")
               (not (yes-or-no-p "This is a spreadsheet; its formulas don't recalculate here.  Edit it as text? ")))
      (user-error "Use b to open it in the web app"))
    (unless buffer
      ;; Start from the newest text, or the cached one when offline.
      (condition-case err
          (sroamer--store (sroamer--call "GET" (sroamer--note-path name)))
        (sroamer-offline (message "%s; editing the downloaded copy" (sroamer--error-text err))))
      (let ((note (sroamer--note name)))
        (setq buffer (generate-new-buffer (format "*SRoamer edit: %s*" name)))
        (with-current-buffer buffer
          (insert (plist-get note :content))
          (if (fboundp 'markdown-mode) (markdown-mode) (text-mode))
          (setq sroamer--name name
                sroamer--base-version (plist-get note :version))
          (sroamer-edit-mode 1)
          (buffer-disable-undo) (buffer-enable-undo)
          (goto-char (point-min))
          (set-buffer-modified-p nil))))
    (sroamer--leave-list)
    (pop-to-buffer-same-window buffer)))

(defun sroamer--put (content base)
  "Save CONTENT as the note of this buffer, on top of version BASE.
Return the saved note."
  (sroamer--call "PUT" (sroamer--note-path sroamer--name)
                 `((content . ,content) ,@(and base `((baseVersion . ,base))))))

(defun sroamer--edit-save ()
  "Save this buffer to the server.  Return t, for `write-contents-functions'."
  (let ((content (save-restriction (widen) (buffer-substring-no-properties (point-min) (point-max)))))
    (condition-case err
        (sroamer--edit-saved (sroamer--put content sroamer--base-version))
      (sroamer-http
       (if (eql (nth 2 err) 409)
           (sroamer--resolve content (alist-get 'current (nth 3 err)))
         (user-error "Not saved: %s" (cadr err))))
      (sroamer-offline
       (user-error "Not saved: %s.  Your changes stay in this buffer" (cadr err)))))
  t)

(defun sroamer--edit-saved (data)
  "Remember that this buffer was saved as DATA."
  (sroamer--store data)
  (setq sroamer--base-version (alist-get 'version data))
  (set-buffer-modified-p nil)
  (sroamer--save-cache)
  (sroamer--refresh-buffers)
  (message "Saved \"%s\"" sroamer--name))

(defun sroamer--resolve (content current)
  "Ask what to do: CONTENT is ours, CURRENT the server's note, nil if deleted."
  (pcase (car (read-multiple-choice
               (if current "The note was changed somewhere else"
                 "The note was deleted or renamed somewhere else")
               '((?k "keep mine" "Save your text over the other version (it stays in the version history)")
                 (?t "use theirs" "Throw your changes away and use the other version")
                 (?c "copy" "Save your text as a new note, and use the other version here")
                 (?q "not now" "Don't save yet; your changes stay in this buffer"))))
    (?k (sroamer--edit-saved (sroamer--put content (alist-get 'version current))))
    (?t (sroamer--use-theirs current))
    (?c (let ((copy (format "%s (my version %s)" sroamer--name (format-time-string "%Y-%m-%d %H.%M"))))
          (sroamer--store (sroamer--call "POST" "/api/notes" `((name . ,copy) (content . ,content))))
          (sroamer--use-theirs current)
          (message "Your version was saved as \"%s\"" copy)))
    (_ (user-error "Not saved"))))

(defun sroamer--use-theirs (current)
  "Replace this buffer's text with the server's note CURRENT."
  (if current
      (progn
        (erase-buffer)
        (insert (alist-get 'content current))
        (goto-char (point-min))
        (sroamer--edit-saved current))
    (remhash sroamer--name sroamer--notes)
    (set-buffer-modified-p nil)
    (sroamer--save-cache)
    (sroamer--refresh-buffers)))

(defun sroamer-edit-finish ()
  "Save the note and close the editor."
  (interactive nil sroamer-edit-mode)
  (when (buffer-modified-p) (sroamer--edit-save))
  (let ((name sroamer--name))
    (kill-buffer)
    (when (sroamer--note name) (sroamer-open name))))

(defun sroamer-edit-cancel ()
  "Close the editor without saving."
  (interactive nil sroamer-edit-mode)
  (let ((name sroamer--name))
    (when (kill-buffer) (when (sroamer--note name) (sroamer-open name)))))

(provide 'sroamer)
;;; sroamer.el ends here
