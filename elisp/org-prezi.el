;;; org-prezi.el --- Zoomable Prezi-like presentations from Org in the browser  -*- lexical-binding: t; -*-

;; Version: 0.1.0
;; Package-Requires: ((emacs "28.1") (org "9.5"))
;; Keywords: outlines, presentation, hypermedia

;;; Commentary:

;; Every Org heading is a node on an infinite, zoomable canvas shown in
;; the browser.  Node parameters live in the heading's PROPERTIES drawer:
;;
;;   PZ_X, PZ_Y     position relative to the parent node (local units)
;;   PZ_SCALE       scale relative to the parent (default 1)
;;   PZ_ROT         rotation in degrees relative to the parent (default 0)
;;   PZ_W, PZ_H     node width / minimal height in local pixels
;;   PZ_TYPE        override the detected type (text, image, video, frame ...)
;;   PZ_EDGE_STYLE  style of edges drawn from this node's links
;;   PZ_NOEDGE      space separated IDs whose links draw no edge
;;
;; Sub-headings are connected to their parent with a cable.  Links of the
;; form [[id:...]] in a node's text are drawn as edges.  Tags: :frame:,
;; :hidden:, :noedges:, :nocable:, :notes: (speaker notes of the parent).
;;
;; Emacs is the single source of truth.  A tiny HTTP server built into
;; this file (no external packages) serves the web app, streams the state
;; to the browser with Server-Sent Events and receives edit operations
;; over POST.  Operations only modify the buffer; saving is up to you.
;;
;; Usage: in an Org buffer run M-x org-prezi-mode.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'org)
(require 'org-id)
(require 'ox-html)
(require 'url-util)
(require 'subr-x)
(require 'browse-url)

(defgroup org-prezi nil
  "Zoomable Prezi-like presentations from Org."
  :group 'org
  :prefix "org-prezi-")

(defcustom org-prezi-port 8090
  "TCP port of the local org-prezi server (bound to 127.0.0.1 only)."
  :type 'integer)

(defcustom org-prezi-open-browser t
  "When non-nil, open the browser when `org-prezi-mode' is enabled."
  :type 'boolean)

(defconst org-prezi--source-dir
  (file-name-directory (or load-file-name buffer-file-name default-directory)))

(defcustom org-prezi-screenshot-dir
  (expand-file-name "org-prezi-shots" temporary-file-directory)
  "Where screenshots of linked web pages are stored."
  :type 'directory)

(defcustom org-prezi-screenshot-size '(1280 . 800)
  "Browser window size (WIDTH . HEIGHT) for web page screenshots."
  :type '(cons integer integer))

(defcustom org-prezi-screenshot-function #'org-prezi-screenshot-auto
  "Function (URL FILE WIDTH HEIGHT) returning the command that saves a PNG."
  :type 'function)

(defcustom org-prezi-web-dir
  (expand-file-name "../web/dist/" org-prezi--source-dir)
  "Directory containing the built web application."
  :type 'directory)

(defconst org-prezi--media-extensions
  '("png" "jpg" "jpeg" "gif" "svg" "webp" "avif"
    "mp4" "m4v" "webm" "ogv" "mov" "pdf"))

(defconst org-prezi--mime-types
  '(("html" . "text/html; charset=utf-8")
    ("js" . "text/javascript; charset=utf-8")
    ("mjs" . "text/javascript; charset=utf-8")
    ("css" . "text/css; charset=utf-8")
    ("json" . "application/json")
    ("svg" . "image/svg+xml") ("png" . "image/png")
    ("jpg" . "image/jpeg") ("jpeg" . "image/jpeg")
    ("gif" . "image/gif") ("webp" . "image/webp") ("avif" . "image/avif")
    ("ico" . "image/x-icon")
    ("woff" . "font/woff") ("woff2" . "font/woff2") ("ttf" . "font/ttf")
    ("mp4" . "video/mp4") ("m4v" . "video/mp4") ("webm" . "video/webm")
    ("ogv" . "video/ogg") ("mov" . "video/quicktime")
    ("pdf" . "application/pdf")))

(defvar org-prezi--server nil "The listening server process.")
(defvar org-prezi--clients nil "Connected Server-Sent Events client processes.")
(defvar org-prezi--buffer nil "The Org buffer being presented.")
(defvar org-prezi--version 0 "Incremented on every state broadcast.")
(defvar org-prezi--acks (make-hash-table :test 'equal)
  "Browser client id -> sequence number of its last applied operation.")
(defvar org-prezi--timer nil "Debounce timer for state broadcasts.")
(defvar org-prezi--ping-timer nil "Keep-alive timer for SSE clients.")
(defvar org-prezi--last-focus nil "ID of the node last reported as focused.")
(defvar org-prezi--html-cache (make-hash-table :test 'equal)
  "Org body text -> exported HTML.")

;;;; Helpers

(defun org-prezi-url ()
  "Return the URL of the presentation."
  (format "http://127.0.0.1:%d/" org-prezi-port))

(defun org-prezi--fmt (n)
  "Format number N compactly for a property value."
  (let ((s (string-trim-right (string-trim-right (format "%.3f" n) "0+") "\\.")))
    (if (member s '("-0" "")) "0" s)))

(defun org-prezi--num (props key)
  "Return numeric value of property KEY in alist PROPS, or :null."
  (let ((v (cdr (assoc key props))))
    (if (and v (string-match-p
                "\\`[ \t]*[-+]?[0-9]*\\.?[0-9]+\\(?:[eE][-+]?[0-9]+\\)?[ \t]*\\'" v))
        (string-to-number v)
      :null)))

(defun org-prezi--fallback-id ()
  "Temporary node id built from the outline path of the heading at point."
  (concat "@" (mapconcat #'identity (org-get-outline-path t) "\x1f")))

(defun org-prezi--body-bounds ()
  "Return (BEG . END) of the text of the heading at point.
The text starts after planning lines and drawers and ends before the
next heading of any level, so sub-headings are never included."
  (save-excursion
    (org-back-to-heading t)
    (let ((end (save-excursion (outline-next-heading) (point))))
      (org-end-of-meta-data t)
      (cons (min (point) end) end))))

(defun org-prezi--file-url (path)
  "URL under which the server serves local file PATH."
  (concat "/file/" (url-hexify-string
                    (expand-file-name path (file-name-directory
                                            (or (buffer-file-name) default-directory))))))

(defun org-prezi--media (body)
  "If BODY consists of a single link to media, return (KIND . SRC).
The link may be bracketed, [[URL]] or [[URL][desc]], or a bare URL."
  (when (or (string-match "\\`\\[\\[\\([^]]+\\)\\]\\(?:\\[[^]]*\\]\\)?\\]\\'" body)
            (string-match "\\`\\(https?://[^ \t\n]+\\)\\'" body))
    (let ((link (match-string 1 body)))
      ;; [[mpv:URL]] – a link meant for mpv in Emacs; play it here as well.
      (when (string-match "\\`mpv:\\(.*\\)\\'" link)
        (setq link (match-string 1 link)))
      ;; Wikimedia Commons file page -> the file itself (served via a redirect).
      (when (string-match "\\`https?://commons\\.wikimedia\\.org/wiki/File:\\([^#?]+\\)" link)
        (setq link (concat "https://commons.wikimedia.org/wiki/Special:FilePath/"
                           (match-string 1 link))))
      (cond
       ((string-match (concat "youtube\\.com/watch\\?\\(?:.*&\\)?v=\\([A-Za-z0-9_-]+\\)"
                              "\\|youtu\\.be/\\([A-Za-z0-9_-]+\\)"
                              "\\|youtube\\.com/\\(?:embed\\|shorts\\)/\\([A-Za-z0-9_-]+\\)")
                      link)
        (cons "youtube" (or (match-string 1 link) (match-string 2 link) (match-string 3 link))))
       ((string-match "vimeo\\.com/\\(?:.*/\\)?\\([0-9]+\\)" link)
        (cons "vimeo" (match-string 1 link)))
       ;; PDF, optionally with a start page: [[book:book.pdf::42]]
       ((let ((case-fold-search t))
          (string-match "\\`\\(book:\\|file:\\|pdf:\\|docview:\\)?\\([^:]+\\.pdf\\)\\(?:::\\([0-9]+\\)\\)?\\'" link))
        (let* ((book (equal (downcase (or (match-string 1 link) "")) "book:"))
               (page (match-string 3 link))
               (file (match-string 2 link))
               ;; book: paths are relative to the user's `books-directory'.
               (file (if (and book (bound-and-true-p books-directory))
                         (expand-file-name file books-directory)
                       file)))
          (cons "pdf" (concat (org-prezi--file-url file)
                              (if page (concat "#page=" page) "")))))
       ((let ((case-fold-search t))
          (string-match "\\`\\(https?://[^ ]+\\.pdf\\)\\(?:#page=\\([0-9]+\\)\\)?\\'" link))
        (cons "pdf" (concat (match-string 1 link)
                            (if (match-string 2 link) (concat "#page=" (match-string 2 link)) ""))))
       ((string-match "\\`\\(?:file:\\)?\\([^:]+\\.\\([A-Za-z0-9]+\\)\\)\\'" link)
        (let ((file (match-string 1 link))
              (ext (downcase (match-string 2 link))))
          (cond ((member ext '("png" "jpg" "jpeg" "gif" "svg" "webp" "avif"))
                 (cons "image" (org-prezi--file-url file)))
                ((member ext '("mp4" "m4v" "webm" "ogv" "mov"))
                 (cons "video" (org-prezi--file-url file))))))
       ((let ((case-fold-search t))
          (string-match "\\`https?://.*\\.\\(png\\|jpe?g\\|gif\\|svg\\|webp\\|avif\\)\\'" link))
        (cons "image" link))
       ((let ((case-fold-search t))
          (string-match "\\`https?://.*\\.\\(mp4\\|m4v\\|webm\\|ogv\\|mov\\)\\'" link))
        (cons "video" link))
       ;; Any other web page: shown as a screenshot of its top.
       ((string-match-p "\\`https?://[^ \t\n]+\\'" link)
        (cons "web" link))))))

;;;; Web page screenshots

(defvar org-prezi--shot-queue nil "Pending screenshots: list of (URL . FILE).")
(defvar org-prezi--shot-process nil "The running screenshot process.")
(defvar org-prezi--shot-status (make-hash-table :test 'equal)
  "URL -> `loading' or `failed' (no entry once the file exists).")

(defun org-prezi--shot-file (url)
  "Screenshot file for URL."
  (expand-file-name (concat (md5 url) ".png") org-prezi-screenshot-dir))

(defcustom org-prezi-chromium-browsers
  '("brave" "brave-browser" "chromium" "chromium-browser" "google-chrome-stable" "google-chrome")
  "Chromium-based browsers tried, in order, for web page screenshots."
  :type '(repeat string))

(defun org-prezi-screenshot-auto (url file width height)
  "Screenshot command with the first available browser.
Chromium-based ones (Brave, Chromium, Chrome) first, then Firefox."
  (let ((chrome (seq-find #'executable-find org-prezi-chromium-browsers)))
    (cond (chrome (org-prezi-screenshot-chromium url file width height chrome))
          ((executable-find "firefox") (org-prezi-screenshot-firefox url file width height))
          (t (list (car org-prezi-chromium-browsers))))))

(defun org-prezi-screenshot-chromium (url file width height &optional program)
  "Command taking a WIDTHxHEIGHT screenshot of URL into FILE with PROGRAM.
PROGRAM is a Chromium-based browser, by default Brave.  It runs headless
with its own profile, so it works while the browser is open."
  (let ((profile (expand-file-name "chromium-profile" org-prezi-screenshot-dir)))
    (make-directory profile t)
    (list (or program "brave") "--headless=new" "--disable-gpu" "--hide-scrollbars"
          "--no-first-run" "--no-default-browser-check" "--mute-audio"
          (concat "--user-data-dir=" profile)
          (format "--window-size=%d,%d" width height)
          (concat "--screenshot=" file) url)))

(defun org-prezi-screenshot-firefox (url file width height)
  "Command line taking a WIDTHxHEIGHT screenshot of URL into FILE with Firefox.
Uses its own profile, so it works while your normal Firefox is open."
  (let ((profile (expand-file-name "firefox-profile" org-prezi-screenshot-dir)))
    (make-directory profile t)
    (list "firefox" "--headless" "--no-remote" "--profile" profile
          "--window-size" (format "%d,%d" width height)
          "--screenshot" file url)))

(defun org-prezi--shot-next ()
  "Start the next queued screenshot, if none is running."
  (unless (process-live-p org-prezi--shot-process)
    (when-let* ((job (pop org-prezi--shot-queue)))
      (let* ((url (car job)) (file (cdr job))
             (cmd (funcall org-prezi-screenshot-function url file
                           (car org-prezi-screenshot-size)
                           (cdr org-prezi-screenshot-size))))
        (if (not (executable-find (car cmd)))
            (progn (puthash url 'failed org-prezi--shot-status)
                   (message "org-prezi: %s not found, no screenshot" (car cmd))
                   (org-prezi--shot-next))
          (let ((proc (make-process
                       :name "org-prezi-screenshot" :command cmd :noquery t
                       :buffer nil :stderr (get-buffer-create "*org-prezi-screenshot*")
                       :sentinel
                       (lambda (p _)
                         (unless (process-live-p p)
                           (if (file-exists-p file)
                               (remhash url org-prezi--shot-status)
                             (puthash url 'failed org-prezi--shot-status))
                           (setq org-prezi--shot-process nil)
                           (org-prezi--schedule-broadcast)
                           (org-prezi--shot-next))))))
            (setq org-prezi--shot-process proc)
            ;; A page that never finishes loading must not block the queue.
            (run-with-timer 45 nil (lambda ()
                                     (when (process-live-p proc)
                                       (delete-process proc))))))))))

(defun org-prezi--web-media (url)
  "Media plist for web page URL; starts taking its screenshot when missing."
  (let ((file (org-prezi--shot-file url)))
    (cond
     ((file-exists-p file)
      (list :kind "web" :src url :thumb (org-prezi--file-url file) :status "ready"))
     ((eq (gethash url org-prezi--shot-status) 'failed)
      (list :kind "web" :src url :thumb :null :status "failed"))
     (t
      (unless (gethash url org-prezi--shot-status)
        (make-directory org-prezi-screenshot-dir t)
        (puthash url 'loading org-prezi--shot-status)
        (setq org-prezi--shot-queue
              (append org-prezi--shot-queue (list (cons url file))))
        (org-prezi--shot-next))
      (list :kind "web" :src url :thumb :null :status "loading")))))

(defun org-prezi-refresh-screenshots ()
  "Delete all cached web page screenshots; they are taken again."
  (interactive)
  (when (file-directory-p org-prezi-screenshot-dir)
    (dolist (f (directory-files org-prezi-screenshot-dir t "\\.png\\'"))
      (delete-file f)))
  (clrhash org-prezi--shot-status)
  (org-prezi--schedule-broadcast))

(defconst org-prezi--id-link-re
  "\\[\\[id:\\([^]]+\\)\\]\\(?:\\[\\([^]]*\\)\\]\\)?\\]")

(defun org-prezi--links (body)
  "Return the list of IDs linked from BODY."
  (let (ids (start 0))
    (while (string-match org-prezi--id-link-re body start)
      (cl-pushnew (match-string 1 body) ids :test #'equal)
      (setq start (match-end 0)))
    (nreverse ids)))

(defun org-prezi--export (body titles)
  "Export Org BODY to an HTML fragment.
ID links become in-presentation links; TITLES maps IDs to titles."
  (let ((text (replace-regexp-in-string
               org-prezi--id-link-re
               (lambda (m)
                 (let ((id (match-string 1 m))
                       (desc (match-string 2 m)))
                   (format "@@html:<a class=\"pz-link\" data-id=\"%s\" href=\"#\">@@%s@@html:</a>@@"
                           (org-html-encode-plain-text id)
                           (or desc (gethash id titles) id))))
               body t t)))
    (condition-case err
        (let ((org-export-with-broken-links 'mark))
          ;; Absolute / ~ paths export as file:///…, which a web page may not
          ;; load: serve them through /file/ instead.
          (replace-regexp-in-string
           "\\(src\\|href\\)=\"file://\\([^\"]+\\)\""
           (lambda (m)
             (format "%s=\"%s\"" (match-string 1 m)
                     (org-prezi--file-url (url-unhex-string (match-string 2 m)))))
           (org-export-string-as
            text 'html t
            '(:with-toc nil :section-numbers nil :with-broken-links mark
              :html-with-latex verbatim :with-sub-superscript {}))
           t t))
      (error (format "<pre class=\"pz-error\">%s\n\n%s</pre>"
                     (org-html-encode-plain-text (error-message-string err))
                     (org-html-encode-plain-text body))))))

(defun org-prezi--html (body titles)
  "Cached HTML of BODY."
  (if (string-empty-p body) ""
    (let ((key (concat body "\0" (mapconcat #'identity (org-prezi--links body) ","))))
      (or (gethash key org-prezi--html-cache)
          (puthash key (org-prezi--export body titles) org-prezi--html-cache)))))

;;;; Reading the buffer

(defun org-prezi--collect ()
  "Return a list of node plists describing the current buffer."
  (let ((nodes '()) (stack '()) (notes '()) (order 0)
        (titles (make-hash-table :test 'equal)))
    (org-with-wide-buffer
     (goto-char (point-min))
     (unless (org-at-heading-p) (outline-next-heading))
     (while (and (org-at-heading-p) (not (eobp)))
       (let* ((level (org-outline-level))
              (tags (mapcar #'substring-no-properties (org-get-tags nil t)))
              (props (org-entry-properties nil 'standard))
              (title (org-get-heading t t t t))
              (bounds (org-prezi--body-bounds))
              (raw (buffer-substring-no-properties (car bounds) (cdr bounds)))
              (body (string-trim raw))
              parent)
         ;; stack entries: (LEVEL . ID) where ID is :skip inside notes
         (while (and stack (>= (caar stack) level)) (pop stack))
         (setq parent (cdar stack))
         (cond
          ((eq parent :skip) (push (cons level :skip) stack))
          ((member "notes" tags)
           (when parent (push (cons parent body) notes))
           (push (cons level :skip) stack))
          (t
           (let* ((id (or (cdr (assoc "ID" props)) (org-prezi--fallback-id)))
                  (media (org-prezi--media body))
                  (type (or (cdr (assoc "PZ_TYPE" props))
                            (and (member "frame" tags) "frame")
                            (car media)
                            "text")))
             (puthash id title titles)
             (push (cons level id) stack)
             (push (list :id id :parent (or parent :null) :level level
                         :order (cl-incf order) :title title
                         :tags (vconcat tags)
                         :x (org-prezi--num props "PZ_X")
                         :y (org-prezi--num props "PZ_Y")
                         :scale (org-prezi--num props "PZ_SCALE")
                         :rot (org-prezi--num props "PZ_ROT")
                         :w (org-prezi--num props "PZ_W")
                         :h (org-prezi--num props "PZ_H")
                         :type type
                         :media (cond ((null media) :null)
                                      ((equal (car media) "web") (org-prezi--web-media (cdr media)))
                                      (t (list :kind (car media) :src (cdr media))))
                         :body body
                         :raw raw
                         :links (vconcat (org-prezi--links body))
                         :noedge (vconcat (split-string (or (cdr (assoc "PZ_NOEDGE" props)) "")))
                         :edgeStyle (or (cdr (assoc "PZ_EDGE_STYLE" props)) :null)
                         :line (line-number-at-pos))
                   nodes))))
         (outline-next-heading))))
    (setq nodes (nreverse nodes))
    (dolist (n nodes)
      (let ((body (plist-get n :body))
            (note (mapconcat #'cdr (seq-filter (lambda (c) (equal (car c) (plist-get n :id)))
                                               (reverse notes))
                             "\n\n")))
        (plist-put n :html (if (equal (plist-get n :media) :null)
                               (org-prezi--html body titles)
                             ""))
        (plist-put n :notes (org-prezi--html note titles))))
    ;; The editor receives the exact text (`:raw') as `body'.
    (mapcar (lambda (n)
              (let ((n (org-plist-delete n :body)))
                (plist-put n :body (plist-get n :raw))
                (org-plist-delete n :raw)))
            nodes)))

(defun org-prezi--settings ()
  "Presentation-wide settings from the lines before the first heading.
Both `#+PROPERTY: PZ_BG #1e2230' and `#+PZ_BG: #1e2230' are accepted.
Returns a hash table mapping upper-case names (\"PZ_BG\") to strings."
  (let ((h (make-hash-table :test 'equal))
        (case-fold-search t))
    (org-with-wide-buffer
     (goto-char (point-min))
     (let ((limit (save-excursion
                    (if (org-at-heading-p) (point)
                      (outline-next-heading) (point)))))
       (while (re-search-forward
               (concat "^[ \t]*#\\+\\(?:property:[ \t]+\\(pz_[a-z0-9_]+\\)"
                       "\\|\\(pz_[a-z0-9_]+\\):\\)[ \t]*\\(.*?\\)[ \t]*$")
               limit t)
         (puthash (upcase (or (match-string-no-properties 1)
                              (match-string-no-properties 2)))
                  (match-string-no-properties 3) h))))
    h))

(defun org-prezi--state ()
  "The full presentation state as a plist ready for `json-serialize'."
  (with-current-buffer org-prezi--buffer
    (let ((title (cadr (assoc "TITLE" (org-collect-keywords '("TITLE"))))))
      (list :type "state"
            :version (cl-incf org-prezi--version)
            :file (buffer-name)
            :title (or title (buffer-name))
            :docTitle (or title :null)
            :settings (org-prezi--settings)
            :acks org-prezi--acks
            :nodes (vconcat (org-prezi--collect))))))

;;;; Writing to the buffer

(defun org-prezi--goto-id (id)
  "Move point to the heading of node ID.  Return non-nil when found."
  (let ((pos (if (string-prefix-p "@" id)
                 (let ((path (split-string (substring id 1) "\x1f")) found)
                   (goto-char (point-min))
                   (while (and (not found) (re-search-forward org-outline-regexp-bol nil t))
                     (when (equal (org-get-outline-path t) path)
                       (setq found (line-beginning-position))))
                   found)
               (org-find-entry-with-id id))))
    (when pos (goto-char pos) t)))

(defun org-prezi--id-at-point ()
  "Node id of the heading containing point, or nil."
  (save-excursion
    (unless (org-before-first-heading-p)
      (org-back-to-heading t)
      (while (and (member "notes" (org-get-tags nil t)) (org-up-heading-safe)))
      (or (org-entry-get nil "ID") (org-prezi--fallback-id)))))

(defun org-prezi--show-heading (id)
  "Move point in the presentation buffer and its windows to node ID."
  (let ((pos (org-with-wide-buffer (and (org-prezi--goto-id id) (point)))))
    (when pos
      (setq org-prezi--last-focus id)
      (when (or (< pos (point-min)) (> pos (point-max))) (widen))
      (goto-char pos)
      (if (fboundp 'org-fold-show-context)
          (org-fold-show-context 'org-goto)
        (with-no-warnings (org-show-context 'org-goto)))
      (dolist (w (get-buffer-window-list (current-buffer) nil t))
        (set-window-point w pos)))))

(defun org-prezi--apply-op (op)
  "Apply the browser operation OP (a plist) to the presentation buffer."
  (let ((kind (plist-get op :op))
        (id (plist-get op :id)))
    (unless (buffer-live-p org-prezi--buffer) (error "No presentation buffer"))
    (unless (stringp id) (error "Missing node id"))
    (with-current-buffer org-prezi--buffer
      (pcase kind
        ("transform"
         (org-with-wide-buffer
          (unless (org-prezi--goto-id id) (error "Unknown node %s" id))
          (when (string-prefix-p "@" id) (org-id-get-create))
          (pcase-dolist (`(,key . ,prop) '((:x . "PZ_X") (:y . "PZ_Y")
                                           (:scale . "PZ_SCALE") (:rot . "PZ_ROT")
                                           (:w . "PZ_W") (:h . "PZ_H")))
            (let ((v (plist-get op key)))
              (when (numberp v)
                (let ((s (org-prezi--fmt v)))
                  (unless (equal s (org-entry-get nil prop))
                    (org-entry-put nil prop s))))))))
        ("text"
         (org-with-wide-buffer
          (unless (org-prezi--goto-id id) (error "Unknown node %s" id))
          (org-prezi--replace-body (plist-get op :base) (plist-get op :body))))
        ("title"
         (org-with-wide-buffer
          (unless (org-prezi--goto-id id) (error "Unknown node %s" id))
          (let ((title (plist-get op :title)))
            (unless (equal (org-get-heading t t t t) (plist-get op :base))
              (error "Konflikt: nadpis bol medzitým zmenený v Emacse"))
            (unless (and (stringp title) (not (string-match-p "\n" title)))
              (error "Neplatný nadpis"))
            (org-edit-headline title))))
        ("create" (org-with-wide-buffer (org-prezi--create-node id op)))
        ("delete"
         (org-with-wide-buffer
          (unless (org-prezi--goto-id id) (error "Unknown node %s" id))
          (unless (equal (org-get-heading t t t t) (plist-get op :base))
            (error "Konflikt: uzol bol medzitým zmenený v Emacse"))
          (let ((beg (line-beginning-position)))
            (org-end-of-subtree t t)
            (delete-region beg (point)))))
        ("link" (org-with-wide-buffer (org-prezi--add-link id (plist-get op :target))))
        ("unlink"
         (org-with-wide-buffer
          (let ((target (plist-get op :target)))
            (unless (stringp target) (error "Missing target"))
            (unless (org-prezi--goto-id id) (error "Unknown node %s" id))
            (pcase (plist-get op :how)
              ("hide" (org-prezi--noedge-set target t))
              ("remove" (org-prezi--remove-links target))
              (_ (error "Unknown unlink mode"))))))
        ("style"
         (org-with-wide-buffer
          (unless (org-prezi--goto-id id) (error "Unknown node %s" id))
          (let ((style (plist-get op :style)))
            (unless (member style '("arrow" "dashed" "curve" "line")) (error "Unknown style %s" style))
            (org-entry-put nil "PZ_EDGE_STYLE" style))))
        ("tag"
         (org-with-wide-buffer
          (unless (org-prezi--goto-id id) (error "Unknown node %s" id))
          (let ((tag (plist-get op :tag)))
            (unless (member tag '("nocable" "noedges" "hidden" "frame")) (error "Unknown tag %s" tag))
            (org-toggle-tag tag (if (plist-get op :on) 'on 'off)))))
        ("move" (org-with-wide-buffer (org-prezi--move-node id op)))
        ("goto" (org-prezi--show-heading id))
        (_ (error "Unknown operation %S" kind))))))

(defun org-prezi--noedge-set (target hide)
  "Add (HIDE non-nil) or remove TARGET in PZ_NOEDGE of the heading at point."
  (let* ((ids (split-string (or (org-entry-get nil "PZ_NOEDGE") "")))
         (ids (if hide (cl-adjoin target ids :test #'equal) (remove target ids))))
    (if ids (org-entry-put nil "PZ_NOEDGE" (string-join ids " "))
      (org-entry-delete nil "PZ_NOEDGE"))))

(defun org-prezi--add-link (id target)
  "Append a link to TARGET at the end of the text of node ID.
When the link exists already but its edge is hidden, show it again."
  (unless (stringp target) (error "Missing target"))
  (unless (org-prezi--goto-id target) (error "Unknown node %s" target))
  (let* ((tid (org-id-get-create))
         (title (org-get-heading t t t t))
         (link (format "[[id:%s][%s]]" tid (replace-regexp-in-string "[][]" "" title))))
    (unless (org-prezi--goto-id id) (error "Unknown node %s" id))
    (when (equal (org-entry-get nil "ID") tid) (error "Uzol nemôže odkazovať sám na seba"))
    (let* ((bounds (org-prezi--body-bounds))
           (beg (car bounds)) (end (cdr bounds))
           (body (buffer-substring-no-properties beg end)))
      (cond
       ((string-match-p (regexp-quote (concat "[[id:" tid "]")) body)
        (org-prezi--noedge-set tid nil))
       ((org-prezi--media (string-trim body))
        (error "Do mediálneho uzla (obrázok, video) sa odkaz pridať nedá"))
       ((string-blank-p body)
        (goto-char beg)
        (unless (bolp) (insert "\n"))
        (insert link "\n"))
       (t
        (goto-char beg)
        (skip-chars-forward " \t\n" end)
        (let ((indent (make-string (current-indentation) ?\s)))
          (goto-char end)
          (skip-chars-backward " \t\n" beg)
          (insert "\n\n" indent link)))))))

(defun org-prezi--remove-links (target)
  "In the text of the heading at point, turn links to TARGET into plain text."
  (let* ((bounds (org-prezi--body-bounds))
         (end (copy-marker (cdr bounds)))
         (re (concat "\\[\\[id:" (regexp-quote target) "\\]\\(?:\\[\\([^]]*\\)\\]\\)?\\]")))
    (save-excursion
     (goto-char (car bounds))
     (while (re-search-forward re end t)
      (if (and (save-excursion (goto-char (match-beginning 0)) (looking-back "^[ \t]*" (line-beginning-position)))
               (looking-at-p "[ \t]*$"))
          ;; A link alone on its line (as added by drawing): remove the line
          ;; and the blank line that separated it.
          (progn
            (delete-region (line-beginning-position) (min (point-max) (1+ (line-end-position))))
            (when (and (save-excursion (forward-line -1) (looking-at-p "[ \t]*$"))
                       (or (eobp) (looking-at-p "[ \t]*$") (org-at-heading-p)))
              (forward-line -1)
              (delete-region (point) (min (point-max) (1+ (line-end-position))))))
        ;; inside a sentence: keep the description as plain text
        (replace-match (or (match-string 1) "") t t))))
    (org-prezi--noedge-set target nil)
    (set-marker end nil)))

(defun org-prezi--move-node (id op)
  "Move the subtree of node ID under `:parent' of OP (nil = top level).
The new position, scale and rotation in OP are written to the moved heading."
  (let ((parent (plist-get op :parent)))
    (unless (org-prezi--goto-id id) (error "Unknown node %s" id))
    (unless (equal (org-get-heading t t t t) (plist-get op :base))
      (error "Konflikt: uzol bol medzitým zmenený v Emacse"))
    (let* ((real-id (org-id-get-create))
           (beg (line-beginning-position))
           (end (save-excursion (org-end-of-subtree t t) (point)))
           level tree)
      (when (stringp parent)
        (unless (org-prezi--goto-id parent) (error "Unknown node %s" parent))
        (when (and (>= (point) beg) (< (point) end))
          (error "Uzol nemožno presunúť do vlastného podstromu"))
        ;; make the parent addressable after the cut
        (setq parent (org-id-get-create))
        (setq level (1+ (org-current-level))))
      ;; Recompute: adding an ID above may have shifted the subtree.
      (org-prezi--goto-id real-id)
      (setq beg (line-beginning-position)
            end (save-excursion (org-end-of-subtree t t) (point))
            tree (buffer-substring beg end))
      (unless (string-suffix-p "\n" tree) (setq tree (concat tree "\n")))
      (delete-region beg end)
      (if (stringp parent)
          (progn (org-prezi--goto-id parent) (org-end-of-subtree t t))
        (goto-char (point-max))
        (setq level 1))
      (unless (bolp) (insert "\n"))
      (let ((at (point)))
        (insert tree)
        ;; shift heading levels of the inserted tree
        (let ((delta (- level (with-temp-buffer (insert tree) (goto-char (point-min))
                                             (org-mode) (org-current-level))))
              (stop (copy-marker (+ at (length tree)))))
          (goto-char at)
          (unless (zerop delta)
            (while (re-search-forward "^\\(\\*+\\) " stop t)
              (replace-match (make-string (max 1 (+ (length (match-string 1)) delta)) ?*) t t nil 1)))
          (set-marker stop nil))
        (goto-char at)))
    (pcase-dolist (`(,key . ,prop) '((:x . "PZ_X") (:y . "PZ_Y") (:scale . "PZ_SCALE") (:rot . "PZ_ROT")))
      (let ((v (plist-get op key)))
        (cond ((numberp v) (org-entry-put nil prop (org-prezi--fmt v)))
              ((and (eq key :scale) (plist-member op :scale)) (org-entry-delete nil prop))
              ((and (eq key :rot) (plist-member op :rot)) (org-entry-delete nil prop)))))))

(defun org-prezi--create-node (id op)
  "Insert a new heading with ID described by OP.
OP may name `:parent' (new last child), `:after' (new next sibling) or
neither (new top-level heading at the end of the buffer)."
  (let ((parent (plist-get op :parent))
        (after (plist-get op :after))
        (title (string-trim (replace-regexp-in-string "[\n\r]+" " " (or (plist-get op :title) ""))))
        level)
    (unless (string-match-p "\\`[A-Za-z0-9_-]\\{6,64\\}\\'" id) (error "Neplatné ID %s" id))
    (when (org-find-entry-with-id id) (error "ID %s už existuje" id))
    (when (string-empty-p title) (setq title "Nový uzol"))
    (cond
     ((stringp after)
      (unless (org-prezi--goto-id after) (error "Unknown node %s" after))
      (setq level (org-current-level))
      (org-end-of-subtree t t))
     ((stringp parent)
      (unless (org-prezi--goto-id parent) (error "Unknown node %s" parent))
      (setq level (1+ (org-current-level)))
      (org-end-of-subtree t t))
     (t (goto-char (point-max)) (setq level 1)))
    (unless (bolp) (insert "\n"))
    (insert (make-string level ?*) " " title "\n")
    (forward-line -1)
    (org-entry-put nil "ID" id)
    (pcase-dolist (`(,key . ,prop) '((:x . "PZ_X") (:y . "PZ_Y") (:scale . "PZ_SCALE")))
      (let ((v (plist-get op key)))
        (when (numberp v) (org-entry-put nil prop (org-prezi--fmt v)))))))

(defun org-prezi--replace-body (base body)
  "Replace the text of the heading at point with BODY.
BASE is the text the browser started editing from; when the buffer no
longer contains it, signal a conflict instead of overwriting.  Blank
lines before and after the text and sub-headings are left untouched."
  (unless (and (stringp base) (stringp body)) (error "Missing body"))
  (let* ((bounds (org-prezi--body-bounds))
         (beg (car bounds)) (end (cdr bounds))
         (current (buffer-substring-no-properties beg end)))
    (unless (equal current base)
      (error "Konflikt: text uzla bol medzitým zmenený v Emacse"))
    (let* ((lead (progn (string-match "\\`\\(?:[ \t]*\n\\)*" current) (match-string 0 current)))
           (trail (progn (string-match "[ \t\n]*\\'" current) (match-string 0 current)))
           (text (string-trim-right body))
           (new (cond ((string-empty-p text) (if (string-empty-p (string-trim current)) current ""))
                      (t (concat lead text (if (string-search "\n" trail) trail "\n"))))))
      (unless (equal new current)
        (save-excursion
          (goto-char beg)
          (delete-region beg end)
          ;; Last heading of a buffer without a final newline.
          (when (and (not (bolp)) (not (string-empty-p new))) (insert "\n"))
          (insert new))))))

;;;; Broadcasting

(defun org-prezi--event (data)
  "Encode plist DATA as one SSE event."
  (encode-coding-string (concat "data: " (json-serialize data) "\n\n") 'utf-8))

(defun org-prezi--send-to-clients (bytes)
  "Send BYTES to every SSE client, dropping dead ones."
  (dolist (p org-prezi--clients)
    (condition-case nil
        (process-send-string p bytes)
      (error (setq org-prezi--clients (delq p org-prezi--clients))))))

(defun org-prezi--broadcast-state ()
  "Send the current state to all clients."
  (setq org-prezi--timer nil)
  (when (and org-prezi--clients (buffer-live-p org-prezi--buffer))
    (org-prezi--send-to-clients (org-prezi--event (org-prezi--state)))))

(defun org-prezi--schedule-broadcast (&rest _)
  "Broadcast the state shortly, coalescing rapid changes."
  (when (timerp org-prezi--timer) (cancel-timer org-prezi--timer))
  (setq org-prezi--timer (run-with-timer 0.25 nil #'org-prezi--broadcast-state)))

(defun org-prezi--post-command ()
  "Tell the browser which node point is in."
  (when org-prezi--clients
    (let ((id (ignore-errors (org-prezi--id-at-point))))
      (when (and id (not (equal id org-prezi--last-focus)))
        (setq org-prezi--last-focus id)
        (org-prezi--send-to-clients (org-prezi--event (list :type "focus" :id id)))))))

(defun org-prezi--ping ()
  "Keep SSE connections alive."
  (org-prezi--send-to-clients ": ping\n\n"))

;;;; HTTP server

(defun org-prezi--send (proc status type body)
  "Send a complete HTTP response and close PROC."
  (let ((bytes (if (multibyte-string-p body) (encode-coding-string body 'utf-8) body)))
    (process-send-string
     proc (format "HTTP/1.1 %d %s\r\nContent-Type: %s\r\nContent-Length: %d\r\nCache-Control: no-store\r\nConnection: close\r\n\r\n"
                  status (pcase status (200 "OK") (400 "Bad Request") (404 "Not Found") (_ "Error"))
                  type (length bytes)))
    (process-send-string proc bytes)
    (process-send-eof proc)))

(defun org-prezi--send-file (proc file)
  "Send FILE to PROC, or a 404."
  (if (not (file-regular-p file))
      (org-prezi--send proc 404 "text/plain" "Not found")
    (org-prezi--send
     proc 200
     (or (cdr (assoc (downcase (or (file-name-extension file) "")) org-prezi--mime-types))
         "application/octet-stream")
     (with-temp-buffer
       (set-buffer-multibyte nil)
       (insert-file-contents-literally file)
       (buffer-string)))))

(defun org-prezi--media-file-p (file)
  "Non-nil when FILE has an extension the server may serve from disk."
  (member (downcase (or (file-name-extension file) "")) org-prezi--media-extensions))

(defun org-prezi--route (proc method path body)
  "Answer request METHOD PATH with BODY on PROC."
  (let ((path (decode-coding-string (url-unhex-string (car (split-string path "?"))) 'utf-8)))
    (cond
     ((and (equal method "GET") (equal path "/api/events"))
      (process-send-string
       proc "HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\nCache-Control: no-cache\r\nConnection: keep-alive\r\n\r\n")
      (push proc org-prezi--clients)
      (when (buffer-live-p org-prezi--buffer)
        (process-send-string proc (org-prezi--event (org-prezi--state)))))
     ((and (equal method "GET") (equal path "/api/state"))
      (org-prezi--send proc 200 "application/json" (json-serialize (org-prezi--state))))
     ((and (equal method "POST") (equal path "/api/op"))
      (let* ((op (json-parse-string body :object-type 'plist :null-object nil :false-object nil))
             (client (plist-get op :client))
             (seq (plist-get op :seq)))
        (org-prezi--apply-op op)
        (when (and (stringp client) (numberp seq))
          (puthash client seq org-prezi--acks)
          (org-prezi--schedule-broadcast))
        (org-prezi--send proc 200 "application/json" "{\"ok\":true}")))
     ((and (equal method "GET") (string-prefix-p "/file/" path))
      (let ((file (substring path 6)))
        (if (org-prezi--media-file-p file)
            (org-prezi--send-file proc file)
          (org-prezi--send proc 404 "text/plain" "Not found"))))
     ((equal method "GET")
      (let* ((web (file-name-as-directory (expand-file-name org-prezi-web-dir)))
             (rel (if (equal path "/") "index.html" (substring path 1)))
             (file (expand-file-name rel web))
             (dir (and (buffer-live-p org-prezi--buffer)
                       (with-current-buffer org-prezi--buffer default-directory))))
        (cond ((and (string-prefix-p web file) (file-regular-p file))
               (org-prezi--send-file proc file))
              ;; Relative media referenced from the Org file (e.g. inline images).
              ((and dir (org-prezi--media-file-p rel))
               (org-prezi--send-file proc (expand-file-name rel dir)))
              (t (org-prezi--send proc 404 "text/plain" "Not found")))))
     (t (org-prezi--send proc 404 "text/plain" "Not found")))))

(defun org-prezi--filter (proc chunk)
  "Accumulate request data for PROC and answer complete requests."
  (let ((data (concat (or (process-get proc :buf) "") chunk)))
    (process-put proc :buf data)
    (when-let ((hend (string-search "\r\n\r\n" data)))
      (let* ((lines (split-string (substring data 0 hend) "\r\n"))
             (req (split-string (car lines) " "))
             (len (or (cl-some (lambda (l)
                                 (when (string-match "\\`content-length:[ \t]*\\([0-9]+\\)" (downcase l))
                                   (string-to-number (match-string 1 (downcase l)))))
                               (cdr lines))
                      0))
             (body (substring data (+ hend 4))))
        (when (>= (length body) len)
          (process-put proc :buf nil)
          (condition-case err
              (org-prezi--route proc (nth 0 req) (or (nth 1 req) "/")
                                (decode-coding-string body 'utf-8))
            (error
             (message "org-prezi: %s" (error-message-string err))
             (ignore-errors
               (org-prezi--send proc 400 "text/plain; charset=utf-8"
                                (error-message-string err))))))))))

(defun org-prezi--sentinel (proc _event)
  "Forget PROC once it is closed."
  (unless (process-live-p proc)
    (setq org-prezi--clients (delq proc org-prezi--clients))))

(defun org-prezi--start-server ()
  "Start the HTTP server unless it is running."
  (unless (process-live-p org-prezi--server)
    (setq org-prezi--server
          (make-network-process
           :name "org-prezi" :server t :host 'local :family 'ipv4
           :service org-prezi-port :noquery t :coding 'binary
           :filter #'org-prezi--filter :sentinel #'org-prezi--sentinel))
    (setq org-prezi--ping-timer (run-with-timer 20 20 #'org-prezi--ping))))

(defun org-prezi-stop-server ()
  "Stop the server and disconnect all browsers."
  (interactive)
  (dolist (p org-prezi--clients) (ignore-errors (delete-process p)))
  (setq org-prezi--clients nil)
  (when (timerp org-prezi--ping-timer) (cancel-timer org-prezi--ping-timer))
  (when (timerp org-prezi--timer) (cancel-timer org-prezi--timer))
  (when (process-live-p org-prezi--server) (delete-process org-prezi--server))
  (setq org-prezi--server nil org-prezi--ping-timer nil org-prezi--timer nil))

;;;; Minor mode

(defun org-prezi--kill-buffer ()
  "Turn the mode off when the presented buffer dies."
  (org-prezi-mode -1))

;;;###autoload
(define-minor-mode org-prezi-mode
  "Present the current Org buffer as a zoomable canvas in the browser."
  :lighter " Prezi"
  (if org-prezi-mode
      (progn
        (unless (derived-mode-p 'org-mode)
          (setq org-prezi-mode nil)
          (user-error "org-prezi-mode works only in Org buffers"))
        (when (and (buffer-live-p org-prezi--buffer)
                   (not (eq org-prezi--buffer (current-buffer))))
          (with-current-buffer org-prezi--buffer (org-prezi-mode -1)))
        (setq org-prezi--buffer (current-buffer))
        (add-hook 'after-change-functions #'org-prezi--schedule-broadcast nil t)
        (add-hook 'post-command-hook #'org-prezi--post-command nil t)
        (add-hook 'kill-buffer-hook #'org-prezi--kill-buffer nil t)
        (org-prezi--start-server)
        (org-prezi--schedule-broadcast)
        (when org-prezi-open-browser (browse-url (org-prezi-url)))
        (message "org-prezi: %s" (org-prezi-url)))
    (remove-hook 'after-change-functions #'org-prezi--schedule-broadcast t)
    (remove-hook 'post-command-hook #'org-prezi--post-command t)
    (remove-hook 'kill-buffer-hook #'org-prezi--kill-buffer t)
    (when (eq org-prezi--buffer (current-buffer))
      (setq org-prezi--buffer nil)
      (org-prezi-stop-server))))

;;;###autoload
(defun org-prezi-open ()
  "Open the presentation in the browser."
  (interactive)
  (browse-url (org-prezi-url)))

;;;; Static export

(defcustom org-prezi-static-template
  (expand-file-name "../web/dist-static/index.html" org-prezi--source-dir)
  "Single-file build of the web app used by `org-prezi-export'."
  :type 'file)

(defun org-prezi--export-copy (file media table)
  "Copy FILE into directory MEDIA once; return its path relative to the export.
TABLE maps source files to their exported names.  Nil when FILE is missing."
  (when (file-regular-p file)
    (or (gethash file table)
        (let ((name (concat (substring (md5 file) 0 8) "-" (file-name-nondirectory file))))
          (make-directory media t)
          (copy-file file (expand-file-name name media) t)
          (puthash file (concat "media/" name) table)))))

(defun org-prezi--export-url (url media table base)
  "Exported form of URL: files from disk are copied to MEDIA.
BASE is the directory relative links are resolved against."
  (let* ((hash (string-search "#" url))
         (path (if hash (substring url 0 hash) url))
         (frag (if hash (substring url hash) ""))
         (file (cond
                ((string-prefix-p "/file/" path)
                 (decode-coding-string (url-unhex-string (substring path 6)) 'utf-8))
                ;; relative link from the Org file, e.g. src="img/x.png"
                ((and (not (string-match-p "\\`\\(?:[a-z][a-z0-9+.-]*:\\|/\\|#\\)" path))
                      (not (string-empty-p path))
                      (org-prezi--media-file-p path))
                 (expand-file-name (url-unhex-string path) base))))
         (new (and file (org-prezi--export-copy file media table))))
    (if new (concat new frag) url)))

(defun org-prezi--export-pdf-script (file media table)
  "Write FILE as a script holding its bytes in base64 (see web/src/pdf.ts).
Return its path relative to the export."
  (let* ((rel (concat (or (gethash file table)
                          (org-prezi--export-copy file media table))
                      ".js"))
         (coding-system-for-write 'binary))
    (with-temp-file (expand-file-name rel (file-name-directory (directory-file-name media)))
      (set-buffer-multibyte nil)
      (insert-file-contents-literally file)
      (base64-encode-region (point-min) (point-max) t)
      (goto-char (point-min))
      (insert (format "window.__preziPdf=window.__preziPdf||{};window.__preziPdf[%S]=\"" rel))
      (goto-char (point-max))
      (insert "\";\n"))
    rel))

(defun org-prezi--export-node (node media table base)
  "NODE (a plist from `org-prezi--state') with its files exported."
  (let* ((fix-html
          (lambda (html)
            (if (not (stringp html)) html
              (replace-regexp-in-string
               "\\(src\\|href\\|poster\\)=\"\\([^\"]*\\)\""
               (lambda (m)
                 (format "%s=\"%s\"" (match-string 1 m)
                         (org-prezi--export-url (match-string 2 m) media table base)))
               html t t))))
         (node (copy-sequence node))
         (m (plist-get node :media)))
    (setq node (plist-put node :html (funcall fix-html (plist-get node :html))))
    (setq node (plist-put node :notes (funcall fix-html (plist-get node :notes))))
    (when (and m (not (eq m :null)))
      (setq m (copy-sequence m))
      (let ((src (plist-get m :src)) (kind (plist-get m :kind)))
        (when (and (equal kind "pdf") (string-prefix-p "/file/" src))
          (let ((file (decode-coding-string
                       (url-unhex-string (substring src 6 (string-search "#" src))) 'utf-8)))
            (when (file-regular-p file)
              (setq m (plist-put m :data (org-prezi--export-pdf-script file media table))))))
        (when (stringp src)
          (setq m (plist-put m :src (org-prezi--export-url src media table base))))
        (when (stringp (plist-get m :thumb))
          (setq m (plist-put m :thumb (org-prezi--export-url (plist-get m :thumb) media table base)))))
      (setq node (plist-put node :media m)))
    node))

;;;###autoload
(defun org-prezi-export (dir)
  "Export the current Org buffer as a static presentation into DIR.
DIR gets index.html (the whole app and the presentation in one file;
opens from disk without Emacs or a server) and media/ with the images,
videos, PDFs and web page screenshots it uses."
  (interactive
   (list (read-directory-name
          "Exportovať do: " nil nil nil
          (concat (file-name-base (or (buffer-file-name) (buffer-name))) "-prezi/"))))
  (unless (derived-mode-p 'org-mode) (user-error "Nie je to Org buffer"))
  (unless (file-readable-p org-prezi-static-template)
    (user-error "Chýba %s (spusti npm run build vo web/)" org-prezi-static-template))
  (let* ((org-prezi--buffer (current-buffer))
         (dir (file-name-as-directory (expand-file-name dir)))
         (media (expand-file-name "media/" dir))
         (base (file-name-directory (or (buffer-file-name) default-directory)))
         (table (make-hash-table :test 'equal))
         (state (org-prezi--state))
         (deadline (+ (float-time) 180)))
    ;; Wait for web page screenshots still being taken.
    (when (or org-prezi--shot-queue (process-live-p org-prezi--shot-process))
      (message "org-prezi: čakám na náhľady webových stránok…")
      (while (and (or org-prezi--shot-queue (process-live-p org-prezi--shot-process))
                  (< (float-time) deadline))
        (accept-process-output nil 0.2))
      (setq state (org-prezi--state)))
    (make-directory dir t)
    (when (file-directory-p media) (delete-directory media t))
    (setq state (plist-put state :nodes
                           (vconcat (mapcar (lambda (n) (org-prezi--export-node n media table base))
                                            (plist-get state :nodes)))))
    (setq state (plist-put state :acks (make-hash-table :test 'equal)))
    (let* ((json (json-serialize state))
           (json (if (multibyte-string-p json) json (decode-coding-string json 'utf-8)))
           ;; "</script>" inside the data must not end the script element.
           (json (replace-regexp-in-string "</" "<\\/" json t t))
           (index (expand-file-name "index.html" dir))
           (coding-system-for-write 'utf-8-unix))
      (with-temp-file index
        (insert-file-contents org-prezi-static-template)
        (goto-char (point-min))
        (when (re-search-forward "<title>[^<]*</title>" nil t)
          (replace-match (concat "<title>" (org-html-encode-plain-text (plist-get state :title))
                                 "</title>")
                         t t))
        (goto-char (point-min))
        (unless (search-forward "<head>" nil t) (error "Neplatná šablóna"))
        (insert "\n<script>window.PREZI_STATE=" json ";</script>"))
      (message "org-prezi: exportované do %s (%d súborov v media/)"
               index (hash-table-count table))
      index)))

(provide 'org-prezi)
;;; org-prezi.el ends here
