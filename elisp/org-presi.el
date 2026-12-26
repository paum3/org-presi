;;; org-presi.el --- Zoomable Prezi-like presentations from Org in the browser  -*- lexical-binding: t; -*-

;; Version: 0.1.0
;; Package-Requires: ((emacs "28.1") (org "9.5"))
;; Keywords: outlines, presentation, hypermedia

;;; Commentary:

;; Every Org heading is a node on an infinite, zoomable canvas shown in
;; the browser.  Node parameters live in the heading's PROPERTIES drawer:
;;
;;   PS_X, PS_Y     position relative to the parent node (local units)
;;   PS_SCALE       scale relative to the parent (default 1)
;;   PS_ROT         rotation in degrees relative to the parent (default 0)
;;   PS_W, PS_H     node width / minimal height in local pixels
;;   PS_TYPE        override the detected type (text, image, video, frame ...)
;;   PS_EDGE_STYLE  style of edges drawn from this node's links
;;   PS_NOEDGE      space separated IDs whose links draw no edge
;;
;; Sub-headings are connected to their parent with a cable.  Links of the
;; form [[id:...]] in a node's text are drawn as edges.  Tags: :frame:
;; (everything below it is laid out inside it and shown in one step),
;; :hidden:, :noedges:, :nocable:, :notes: (speaker notes of the parent).
;;
;; Emacs is the single source of truth.  A tiny HTTP server built into
;; this file (no external packages) serves the web app, streams the state
;; to the browser with Server-Sent Events and receives edit operations
;; over POST.  Operations only modify the buffer; saving is up to you.
;;
;; Usage: in an Org buffer run M-x org-presi-mode.
;; M-x org-presi-board covers the presentation with a blank board you
;; write on from the minibuffer (C-k . returns).  M-x org-presi-set-theme
;; and M-x org-presi-cycle-theme change PS_THEME.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'org)
(require 'org-id)
(require 'ox-html)
(require 'url-util)
(require 'subr-x)
(require 'browse-url)

(defgroup org-presi nil
  "Zoomable Prezi-like presentations from Org."
  :group 'org
  :prefix "org-presi-")

(defcustom org-presi-port 8090
  "TCP port of the local org-presi server (bound to 127.0.0.1 only)."
  :type 'integer)

(defcustom org-presi-open-browser t
  "When non-nil, open the browser when `org-presi-mode' is enabled."
  :type 'boolean)

(defconst org-presi--source-dir
  (file-name-directory (or load-file-name buffer-file-name default-directory)))

(defcustom org-presi-screenshot-dir
  (expand-file-name "org-presi-shots" temporary-file-directory)
  "Where screenshots of linked web pages are stored."
  :type 'directory)

(defcustom org-presi-screenshot-size '(1280 . 800)
  "Browser window size (WIDTH . HEIGHT) for web page screenshots."
  :type '(cons integer integer))

(defcustom org-presi-screenshot-function #'org-presi-screenshot-auto
  "Function (URL FILE WIDTH HEIGHT) returning the command that saves a PNG."
  :type 'function)

(defcustom org-presi-web-dir
  (expand-file-name "../web/dist/" org-presi--source-dir)
  "Directory containing the built web application."
  :type 'directory)

(defconst org-presi--media-extensions
  '("png" "jpg" "jpeg" "gif" "svg" "webp" "avif"
    "mp4" "m4v" "webm" "ogv" "mov" "pdf"))

(defconst org-presi--mime-types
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

(defvar org-presi--server nil "The listening server process.")
(defvar org-presi--clients nil "Connected Server-Sent Events client processes.")
(defvar org-presi--buffer nil "The Org buffer being presented.")
(defvar org-presi--version 0 "Incremented on every state broadcast.")
(defvar org-presi--acks (make-hash-table :test 'equal)
  "Browser client id -> sequence number of its last applied operation.")
(defvar org-presi--timer nil "Debounce timer for state broadcasts.")
(defvar org-presi--ping-timer nil "Keep-alive timer for SSE clients.")
(defvar org-presi--last-focus nil "ID of the node last reported as focused.")
(defvar org-presi--rendering nil
  "Non-nil while org-presi exports node text for the browser.
Ordinary Org export then gets no previews (see `org-presi-export-previews').")
(defvar org-presi--arrange-request 0 "Number of the last `org-presi-arrange' request.")
(defvar org-presi--arrange-done nil "Arrange requests already written to the buffer.")
(defvar org-presi--html-cache (make-hash-table :test 'equal)
  "Org body text -> exported HTML.")

;;;; Helpers

(defun org-presi-url ()
  "Return the URL of the presentation."
  (format "http://127.0.0.1:%d/" org-presi-port))

(defun org-presi--fmt (n)
  "Format number N compactly for a property value."
  (let ((s (string-trim-right (string-trim-right (format "%.3f" n) "0+") "\\.")))
    (if (member s '("-0" "")) "0" s)))

(defun org-presi--num (props key)
  "Return numeric value of property KEY in alist PROPS, or :null."
  (let ((v (cdr (assoc key props))))
    (if (and v (string-match-p
                "\\`[ \t]*[-+]?[0-9]*\\.?[0-9]+\\(?:[eE][-+]?[0-9]+\\)?[ \t]*\\'" v))
        (string-to-number v)
      :null)))

(defun org-presi--fallback-id ()
  "Temporary node id built from the outline path of the heading at point."
  (concat "@" (mapconcat #'identity (org-get-outline-path t) "\x1f")))

(defun org-presi--body-bounds ()
  "Return (BEG . END) of the text of the heading at point.
The text starts after planning lines and drawers and ends before the
next heading of any level, so sub-headings are never included."
  (save-excursion
    (org-back-to-heading t)
    (let ((end (save-excursion (outline-next-heading) (point))))
      (org-end-of-meta-data t)
      (cons (min (point) end) end))))

(defun org-presi--file-url (path)
  "URL under which the server serves local file PATH."
  (concat "/file/" (url-hexify-string
                    (expand-file-name path (file-name-directory
                                            (or (buffer-file-name) default-directory))))))

(defun org-presi--media (body)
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
          (cons "pdf" (concat (org-presi--file-url file)
                              (if page (concat "#page=" page) "")))))
       ((let ((case-fold-search t))
          (string-match "\\`\\(https?://[^ ]+\\.pdf\\)\\(?:#page=\\([0-9]+\\)\\)?\\'" link))
        (cons "pdf" (concat (match-string 1 link)
                            (if (match-string 2 link) (concat "#page=" (match-string 2 link)) ""))))
       ((string-match "\\`\\(?:file:\\)?\\([^:]+\\.\\([A-Za-z0-9]+\\)\\)\\'" link)
        (let ((file (match-string 1 link))
              (ext (downcase (match-string 2 link))))
          (cond ((member ext '("png" "jpg" "jpeg" "gif" "svg" "webp" "avif"))
                 (cons "image" (org-presi--file-url file)))
                ((member ext '("mp4" "m4v" "webm" "ogv" "mov"))
                 (cons "video" (org-presi--file-url file))))))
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

(defvar org-presi--shot-queue nil "Pending screenshots: list of (URL . FILE).")
(defvar org-presi--shot-process nil "The running screenshot process.")
(defvar org-presi--shot-status (make-hash-table :test 'equal)
  "URL -> `loading' or `failed' (no entry once the file exists).")
(defvar org-presi--shot-retried (make-hash-table :test 'equal)
  "URLs whose screenshot was already tried a second time.")

(defun org-presi--shot-file (url)
  "Screenshot file for URL."
  (expand-file-name (concat (md5 url) ".png") org-presi-screenshot-dir))

(defcustom org-presi-chromium-browsers
  '("brave" "brave-browser" "chromium" "chromium-browser" "google-chrome-stable" "google-chrome")
  "Chromium-based browsers tried, in order, for web page screenshots."
  :type '(repeat string))

(defun org-presi-screenshot-auto (url file width height)
  "Screenshot command with the first available browser.
Chromium-based ones (Brave, Chromium, Chrome) first, then Firefox."
  (let ((chrome (seq-find #'executable-find org-presi-chromium-browsers)))
    (cond (chrome (org-presi-screenshot-chromium url file width height chrome))
          ((executable-find "firefox") (org-presi-screenshot-firefox url file width height))
          (t (list (car org-presi-chromium-browsers))))))

(defun org-presi-screenshot-chromium (url file width height &optional program)
  "Command taking a WIDTHxHEIGHT screenshot of URL into FILE with PROGRAM.
PROGRAM is a Chromium-based browser, by default Brave.  It runs headless
with its own profile, so it works while the browser is open."
  (let ((profile (expand-file-name "chromium-profile" org-presi-screenshot-dir)))
    (make-directory profile t)
    (list (or program "brave") "--headless=new" "--disable-gpu" "--hide-scrollbars"
          "--no-first-run" "--no-default-browser-check" "--mute-audio"
          (concat "--user-data-dir=" profile)
          (format "--window-size=%d,%d" width height)
          (concat "--screenshot=" file) url)))

(defun org-presi-screenshot-firefox (url file width height)
  "Command line taking a WIDTHxHEIGHT screenshot of URL into FILE with Firefox.
Uses its own profile, so it works while your normal Firefox is open."
  (let ((profile (expand-file-name "firefox-profile" org-presi-screenshot-dir)))
    (make-directory profile t)
    (list "firefox" "--headless" "--no-remote" "--profile" profile
          "--window-size" (format "%d,%d" width height)
          "--screenshot" file url)))

(defun org-presi--shot-next ()
  "Start the next queued screenshot, if none is running."
  (unless (process-live-p org-presi--shot-process)
    (when-let* ((job (pop org-presi--shot-queue)))
      (let* ((url (car job)) (file (cdr job))
             (cmd (funcall org-presi-screenshot-function url file
                           (car org-presi-screenshot-size)
                           (cdr org-presi-screenshot-size))))
        (if (not (executable-find (car cmd)))
            (progn (puthash url 'failed org-presi--shot-status)
                   (message "org-presi: %s not found, no screenshot" (car cmd))
                   (org-presi--shot-next))
          (let ((proc (make-process
                       :name "org-presi-screenshot" :command cmd :noquery t
                       :buffer nil :stderr (get-buffer-create "*org-presi-screenshot*")
                       :sentinel
                       (lambda (p _)
                         (unless (process-live-p p)
                           (cond
                            ((file-exists-p file) (remhash url org-presi--shot-status))
                            ;; A headless browser may hang on the very first run
                            ;; with a new profile; the next run is fast: retry once.
                            ((not (gethash url org-presi--shot-retried))
                             (puthash url t org-presi--shot-retried)
                             (push (cons url file) org-presi--shot-queue))
                            (t (puthash url 'failed org-presi--shot-status)))
                           (setq org-presi--shot-process nil)
                           (org-presi--schedule-broadcast)
                           (org-presi--shot-next))))))
            (setq org-presi--shot-process proc)
            ;; A page that never finishes loading must not block the queue.
            (run-with-timer 45 nil (lambda ()
                                     (when (process-live-p proc)
                                       (delete-process proc))))))))))

(defun org-presi--web-media (url)
  "Media plist for web page URL; starts taking its screenshot when missing."
  (let ((file (org-presi--shot-file url)))
    (cond
     ((file-exists-p file)
      (list :kind "web" :src url :thumb (org-presi--file-url file) :status "ready"))
     ((eq (gethash url org-presi--shot-status) 'failed)
      (list :kind "web" :src url :thumb :null :status "failed"))
     (t
      (unless (gethash url org-presi--shot-status)
        (make-directory org-presi-screenshot-dir t)
        (puthash url 'loading org-presi--shot-status)
        (setq org-presi--shot-queue
              (append org-presi--shot-queue (list (cons url file))))
        (org-presi--shot-next))
      (list :kind "web" :src url :thumb :null :status "loading")))))

(defun org-presi-refresh-screenshots ()
  "Delete all cached web page screenshots; they are taken again."
  (interactive)
  (when (file-directory-p org-presi-screenshot-dir)
    (dolist (f (directory-files org-presi-screenshot-dir t "\\.png\\'"))
      (delete-file f)))
  (clrhash org-presi--shot-status)
  (clrhash org-presi--shot-retried)
  (org-presi--schedule-broadcast))

(defconst org-presi--id-link-re
  "\\[\\[id:\\([^]]+\\)\\]\\(?:\\[\\([^]]*\\)\\]\\)?\\]")

(defun org-presi--links (body)
  "Return the list of IDs linked from BODY."
  (let (ids (start 0))
    (while (string-match org-presi--id-link-re body start)
      (cl-pushnew (match-string 1 body) ids :test #'equal)
      (setq start (match-end 0)))
    (nreverse ids)))

;;;; Pictures and videos inside the text

(defconst org-presi--video-re "\\.\\(?:mp4\\|m4v\\|webm\\|ogv\\|mov\\)\\'"
  "Paths of videos shown in the text like pictures.")

(defvar org-presi--media-index nil
  "Number of the last resizable picture or video in the text being exported.")

(defun org-presi--inline-media-rules ()
  "`org-html-inline-image-rules' extended with videos."
  (mapcar (lambda (rule)
            (if (member (car rule) '("file" "http" "https"))
                (cons (car rule) (concat "\\(?:" (cdr rule) "\\)\\|" org-presi--video-re))
              rule))
          (or org-html-inline-image-rules
              '(("file" . "\\.png\\'") ("http" . "\\.png\\'") ("https" . "\\.png\\'")))))

(defun org-presi--link-player (link)
  "(KIND . SRC) when LINK is a video played in the text.
KIND is \"youtube\" or \"vimeo\" (SRC is the video ID) for a link without
a description.  An [[mpv:…]] link (meant for mpv in Emacs) is played here
too, even with a description: YouTube, Vimeo or a video file (KIND
\"video\", SRC its URL)."
  (let* ((raw (or (org-element-property :raw-link link) ""))
         ;; without an mpv link type defined, Org parses it as a fuzzy link
         (mpv (string-prefix-p "mpv:" raw)))
    (and (or (null (org-element-contents link)) mpv)
         (or mpv (member (org-element-property :type link) '("http" "https")))
         (let ((m (org-presi--media (concat "[[" raw "]]"))))
           (and (member (car m) (if mpv '("youtube" "vimeo" "video") '("youtube" "vimeo")))
                m)))))

(defun org-presi--player-html (player width)
  "HTML of a PLAYER (KIND . SRC) in the text, WIDTH or nil.
See `org-presi--link-player'.  YouTube and Vimeo get the same markup as a
media node: a thumbnail the browser replaces with the player on click."
  (let ((id (org-html-encode-plain-text (cdr player)))
        (style (if (and width (string-match "\\`[0-9.]+\\(px\\|%\\|em\\)?\\'" width))
                   (format "width:%s%s" width (if (match-string 1 width) "" "px"))
                 "")))
    (if (equal (car player) "video")
        (format "<video controls preload=\"metadata\" playsinline src=\"%s\"%s></video>"
                id (if (string-empty-p style) "" (format " style=\"%s\"" style)))
      (format "<span class=\"embed\" data-kind=\"%s\" data-src=\"%s\" style=\"background-image:url(%s)%s\"><button class=\"play\" aria-label=\"Play\">▶</button></span>"
              (car player) id
              (if (equal (car player) "youtube")
                  (format "https://img.youtube.com/vi/%s/hqdefault.jpg" id)
                (format "https://vumbnail.com/%s.jpg" id))
              (if (string-empty-p style) "" (concat ";" style))))))

(defun org-presi--resizable-media-p (link rules)
  "Non-nil if LINK is a picture or video alone in its paragraph.
Videos include YouTube and Vimeo.  Its width is then set with
#+ATTR_HTML on that paragraph.  RULES are the inline media rules (see
`org-presi--inline-media-rules')."
  (and (or (and (null (org-element-contents link))
                (org-export-inline-image-p link rules))
           (org-presi--link-player link))
       (let ((par (org-element-parent link)))
         (and (eq (org-element-type par) 'paragraph)
              (cl-every (lambda (c) (or (eq c link) (and (stringp c) (string-blank-p c))))
                        (org-element-contents par))))))

(defun org-presi--html-link (link desc info)
  "Like `org-html-link', but videos become <video> elements.
Pictures and videos alone in their paragraph are numbered in
data-pz-media, so the browser can resize them (see the \"media-size\" op)."
  (let* ((player (and (org-presi--resizable-media-p
                        link (plist-get info :html-inline-image-rules))
                       (org-presi--link-player link)))
         (html (if player
                   (org-presi--player-html
                    player (plist-get (org-export-read-attribute
                                       :attr_html (org-element-parent link))
                                      :width))
                 (org-html-link link desc info)))
         (path (or (org-element-property :path link) "")))
    (when (and (string-prefix-p "<img" html)
               (let ((case-fold-search t)) (string-match-p org-presi--video-re path)))
      (setq html (concat "<video controls preload=\"metadata\" playsinline"
                         (replace-regexp-in-string "[ \t]*/?>\\'" "></video>" (substring html 4)))))
    (if (and org-presi--media-index
             (org-presi--resizable-media-p link (plist-get info :html-inline-image-rules)))
        (let ((i (cl-incf org-presi--media-index)))
          (if (string-match "\\`<\\(img\\|video\\|span\\)" html)
              (replace-match (format "<\\1 data-pz-media=\"%d\"" i) t nil html)
            html))
      html)))

(defvar org-presi--html-backend
  (org-export-create-backend :parent 'html :transcoders '((link . org-presi--html-link)))
  "HTML export with videos in the text and resizable pictures.")

(defun org-presi--set-media-width (index width)
  "Set the width of picture or video INDEX in the text of the heading at point.
INDEX counts the pictures and videos alone in their paragraph, as numbered
by `org-presi--html-link'.  WIDTH is in pixels; it goes to #+ATTR_HTML."
  (unless (and (natnump index) (numberp width) (> width 0))
    (error "Invalid picture size"))
  (let* ((bounds (org-presi--body-bounds))
         (rules (org-presi--inline-media-rules))
         (width (number-to-string (round width)))
         (pos (save-restriction
                (narrow-to-region (car bounds) (cdr bounds))
                (let ((links (org-element-map (org-element-parse-buffer) 'link
                               (lambda (l) (and (org-presi--resizable-media-p l rules) l)))))
                  (when-let* ((link (nth index links)))
                    (org-element-property :begin link))))))
    (unless pos (error "Conflict: the picture was changed in Emacs in the meantime"))
    (save-excursion
      ;; The link is alone on the first line of its paragraph; the
      ;; affiliated keywords (#+CAPTION, #+ATTR_HTML…) are the lines above.
      (goto-char pos)
      (beginning-of-line)
      (let ((first (point))
            (case-fold-search t)
            attr)
        (while (and (not (bobp))
                    (save-excursion
                      (forward-line -1)
                      (looking-at-p "^[ \t]*#\\+[a-z_]+\\(?:\\[[^]\n]*\\]\\)?:")))
          (forward-line -1)
          (when (and (not attr) (looking-at "^[ \t]*#\\+attr_html:.*$"))
            (setq attr (cons (match-beginning 0) (match-end 0)))))
        (if attr
            (let ((line (buffer-substring (car attr) (cdr attr))))
              (setq line
                    (if (string-match ":width\\(?:[ \t]+[^ \t:]\\S-*\\)?" line)
                        (replace-match (concat ":width " width) t t line)
                      (concat (string-trim-right line) " :width " width)))
              (goto-char (car attr))
              (delete-region (car attr) (cdr attr))
              (insert line))
          (goto-char first)
          (insert (make-string (current-indentation) ?\s) "#+ATTR_HTML: :width " width "\n"))))))

(defun org-presi--export (body titles)
  "Export Org BODY to an HTML fragment.
ID links become in-presentation links; TITLES maps IDs to titles."
  (let ((text (replace-regexp-in-string
               org-presi--id-link-re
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
                     (org-presi--file-url (url-unhex-string (match-string 2 m)))))
           (let ((org-presi--rendering t)
                 (org-presi--media-index -1))
             (org-export-string-as
              text org-presi--html-backend t
              ;; LaTeX stays as written: the browser renders it with KaTeX.
              ;; Without this the user's `org-html-with-latex' applies,
              ;; which may make Org render images of every formula.
              `(:with-toc nil :section-numbers nil :with-broken-links mark
                :with-latex verbatim :with-sub-superscript {}
                ;; videos are inlined like images (see `org-presi--html-link')
                :html-inline-image-rules ,(org-presi--inline-media-rules))))
           t t))
      (error (format "<pre class=\"pz-error\">%s\n\n%s</pre>"
                     (org-html-encode-plain-text (error-message-string err))
                     (org-html-encode-plain-text body))))))

(defun org-presi--title-html (title titles)
  "HTML of the heading TITLE: its emphasis, links and LaTeX rendered.
TITLES maps IDs to titles.  When TITLE does not export as a single
paragraph (it looks like a list item, say), it is shown as plain text."
  (let ((html (string-trim (org-presi--html title titles))))
    (if (string-match "\\`<p>\\(\\(?:.\\|\n\\)*?\\)</p>\\'" html)
        (string-trim (replace-regexp-in-string "\n" " " (match-string 1 html)))
      (org-html-encode-plain-text title))))

(defun org-presi--html (body titles &optional base)
  "Cached HTML of BODY.
BASE is the directory of the file BODY comes from when it is not the
presentation; relative links to media are then served from there."
  (if (string-empty-p body) ""
    (let ((key (concat body "\0" (mapconcat #'identity (org-presi--links body) ",")
                       "\0" (or base ""))))
      (or (gethash key org-presi--html-cache)
          (let ((html (org-presi--export body titles)))
            (unless (not base)
              (setq html
                    (replace-regexp-in-string
                     "\\(src\\|href\\)=\"\\([^\"#:/][^\":]*\\)\""
                     (lambda (m)
                       (let ((path (match-string 2 m)))
                         (if (org-presi--media-file-p path)
                             (format "%s=\"%s\"" (match-string 1 m)
                                     (concat "/file/" (url-hexify-string
                                                       (expand-file-name (url-unhex-string path) base))))
                           m)))
                     html t t)))
            ;; A failed export is not cached, so it is retried next time.
            (if (string-prefix-p "<pre class=\"pz-error\">" html) html
              (puthash key html org-presi--html-cache)))))))

;;;; Embedded content (a node showing a heading of another file)

(defconst org-presi-embed-max-depth 4
  "How deep embedded content may embed further content.")

(defvar org-presi--embedding nil
  "Embed targets being collected, (BUFFER . POSITION), to detect cycles.")

(defvar org-presi--embed-buffers nil
  "Buffers whose content is embedded; their changes update the browser.")

(defvar org-presi--sources (make-hash-table :test 'equal)
  "(BUFFER . INNER-ID) -> ids of the nodes showing that heading of an embedded file.
INNER-ID is the heading's ID or outline path there, as `org-presi--id-at-point'
returns it.  Rebuilt by `org-presi--collect'.")

(defvar org-presi--order nil
  "Nodes in presentation order from the last collect: list of (ID . HIDDEN).")

(defconst org-presi--embed-sep "\x1e"
  "Separates the id of an embed node from the id of embedded content.
An embedded node has the id \"@@EMBED-ID<sep>INNER-ID\" where INNER-ID is
its ID property (or outline path) in the source file.  The prefix keeps
content embedded twice apart.")

(defun org-presi--embed-link (body)
  "If BODY is a single link that may embed content, return the link."
  (when (string-match "\\`\\[\\[\\(\\(?:id\\|file\\):[^]]+\\)\\]\\(?:\\[[^]]*\\]\\)?\\]\\'" body)
    (let ((l (match-string 1 body)))
      (when (or (string-prefix-p "id:" l)
                (string-match-p "\\`file:[^:]+\\.org\\(?:::.*\\)?\\'" l))
        l))))

(defun org-presi--embed-resolve (link)
  "Resolve embed LINK written in the current buffer.
Return nil when LINK points into the current buffer (it is an ordinary
link then), a string describing an error, or a plist (:buffer :pos
:label) where POS is the heading, or nil for a whole file."
  (condition-case err
      (if (string-prefix-p "id:" link)
          (let ((id (substring link 3)))
            (unless (org-find-entry-with-id id)
              ;; Only look it up: `org-id-find' would rescan every Org file
              ;; on each refresh while the ID is missing.
              (let* ((file (org-id-find-id-file id))
                     (m (and file (file-exists-p file)
                             (org-id-find-id-in-file id file 'marker))))
                (if (not m)
                    (format "ID %s not found (M-x org-id-update-id-locations)" id)
                  (list :buffer (marker-buffer m) :pos (marker-position m)
                        :label (with-current-buffer (marker-buffer m)
                                 (org-with-point-at m
                                   (concat (buffer-name) " › " (org-get-heading t t t t)))))))))
        (string-match "\\`file:\\([^:]+\\)\\(?:::\\(.*\\)\\)?\\'" link)
        (let* ((file (expand-file-name (match-string 1 link)))
               (search (match-string 2 link)))
          (cond
           ((not (file-readable-p file)) (format "File %s does not exist" file))
           ((and buffer-file-name (file-equal-p file buffer-file-name))
            "Content from the same file is not embedded – use an [[id:…]] link")
           (t
            (let ((buf (or (find-buffer-visiting file) (find-file-noselect file t))))
              (with-current-buffer buf
                (unless (derived-mode-p 'org-mode) (org-mode))
                (org-with-wide-buffer
                 (let ((pos (cond ((null search) nil)
                                  ((string-prefix-p "*" search)
                                   (org-find-exact-headline-in-buffer (substring search 1) nil t))
                                  ((string-prefix-p "#" search)
                                   (org-find-property "CUSTOM_ID" (substring search 1)))
                                  (t :unsupported))))
                   (cond
                    ((eq pos :unsupported)
                     (format "Unsupported link %s (use ::*Heading or ::#custom-id)" search))
                    ((and search (not pos)) (format "%s not found in %s" search (buffer-name)))
                    (t (list :buffer buf :pos pos
                             :label (if pos
                                        (concat (buffer-name) " › "
                                                (save-excursion (goto-char pos) (org-get-heading t t t t)))
                                      (buffer-name)))))))))))))
    (error (error-message-string err))))

(defun org-presi--embed-watch (buffer)
  "Update the browser when embedded BUFFER changes."
  (unless (or (eq buffer org-presi--buffer) (memq buffer org-presi--embed-buffers))
    (push buffer org-presi--embed-buffers)
    (with-current-buffer buffer
      (add-hook 'after-change-functions #'org-presi--schedule-broadcast nil t)
      ;; moving in the embedded file focuses the presentation too
      (add-hook 'post-command-hook #'org-presi--post-command nil t))))

(defun org-presi--embed-unwatch ()
  "Stop watching embedded buffers."
  (dolist (b org-presi--embed-buffers)
    (when (buffer-live-p b)
      (with-current-buffer b
        (remove-hook 'after-change-functions #'org-presi--schedule-broadcast t)
        (remove-hook 'post-command-hook #'org-presi--post-command t))))
  (setq org-presi--embed-buffers nil))

(defun org-presi--embed-collect (target embed-id embed-level order titles)
  "Nodes and notes of embed TARGET (from `org-presi--embed-resolve').
The top headings become children of node EMBED-ID at EMBED-LEVEL + 1.
Return (NODES NOTES BODY BASE) where BODY is the text of the target
heading, shown in the embed node itself."
  (let* ((buf (plist-get target :buffer))
         (pos (plist-get target :pos))
         (key (cons buf pos)))
    (cond
     ((member key org-presi--embedding) (list nil nil :cycle nil))
     ((>= (length org-presi--embedding) org-presi-embed-max-depth) (list nil nil :deep nil))
     (t
      (org-presi--embed-watch buf)
      (with-current-buffer buf
        (org-with-wide-buffer
         (let* ((org-presi--embedding (cons key org-presi--embedding))
                (base (file-name-directory (or buffer-file-name default-directory)))
                beg end shift body)
           (if pos
               (progn
                 (goto-char pos)
                 ;; the cursor in the target heading focuses the embed node
                 (push embed-id (gethash (cons buf (or (org-entry-get nil "ID") (org-presi--fallback-id)))
                                         org-presi--sources))
                 (let ((b (org-presi--body-bounds)))
                   (setq body (string-trim (buffer-substring-no-properties (car b) (cdr b)))
                         beg (cdr b)
                         end (save-excursion (org-end-of-subtree t t) (point))
                         shift (- embed-level (org-outline-level)))))
             (setq body "" beg (point-min) end (point-max) shift embed-level))
           (let ((r (org-presi--walk beg end embed-id shift
                                     (concat "@@" embed-id org-presi--embed-sep)
                                     order titles)))
             (list (car r) (cdr r) body base)))))))))

;;;; Reading the buffer

(defun org-presi--walk (beg end base-parent level-shift prefix order titles)
  "Collect the headings between BEG and END of the current buffer.
The top headings get BASE-PARENT as parent, LEVEL-SHIFT is added to all
levels, PREFIX (nil in the presentation buffer) is put before the ids of
embedded nodes.  ORDER is a cons cell whose car counts nodes, TITLES maps
IDs to titles.  Return (NODES . NOTES), NODES in order; each node carries
`:base' (directory for media, nil in the presentation) until the end of
`org-presi--collect'."
  (let (nodes notes stack own
        (base (and prefix (file-name-directory (or buffer-file-name default-directory)))))
    (save-excursion
      (goto-char beg)
      (unless (org-at-heading-p) (outline-next-heading))
      (while (and (org-at-heading-p) (< (point) end))
        (let* ((level (+ level-shift (org-outline-level)))
               (tags (mapcar #'substring-no-properties (org-get-tags nil t)))
               (props (org-entry-properties nil 'standard))
               (title (org-get-heading t t t t))
               (bounds (org-presi--body-bounds))
               (raw (buffer-substring-no-properties (car bounds) (cdr bounds)))
               (body (string-trim raw))
               parent)
          ;; stack entries: (LEVEL . ID) where ID is :skip inside notes
          (while (and stack (>= (caar stack) level)) (pop stack))
          (setq parent (if stack (cdar stack) base-parent))
          (cond
           ((eq parent :skip) (push (cons level :skip) stack))
           ((member "notes" tags)
            (when parent (push (list parent body base) notes))
            (push (cons level :skip) stack))
           (t
            (let* ((raw-id (or (cdr (assoc "ID" props)) (org-presi--fallback-id)))
                   (id (concat prefix raw-id))
                   (elink (org-presi--embed-link body))
                   (target (and elink (org-presi--embed-resolve elink)))
                   (media (and (not target) (org-presi--media body)))
                   (type (or (cdr (assoc "PS_TYPE" props))
                             (and (member "frame" tags) "frame")
                             (and target "embed")
                             (car media)
                             "text"))
                   (node (list :id id :parent (or parent :null) :level level
                               :order (cl-incf (car order)) :title title
                               :tags (vconcat tags)
                               :x (org-presi--num props "PS_X")
                               :y (org-presi--num props "PS_Y")
                               :scale (org-presi--num props "PS_SCALE")
                               :rot (org-presi--num props "PS_ROT")
                               :w (org-presi--num props "PS_W")
                               :h (org-presi--num props "PS_H")
                               :type type
                               :media (cond ((null media) :null)
                                            ((equal (car media) "web") (org-presi--web-media (cdr media)))
                                            (t (list :kind (car media) :src (cdr media))))
                               :ext (if prefix t :false)
                               :embed :null
                               :body body
                               :raw raw
                               :base base
                               :links (vconcat (cl-remove-duplicates
                                                (append (org-presi--links body)
                                                        (split-string (or (cdr (assoc "PS_LINKS" props)) "")))
                                                :test #'equal :from-end t))
                               :noedge (vconcat (split-string (or (cdr (assoc "PS_NOEDGE" props)) "")))
                               :edgeStyle (or (cdr (assoc "PS_EDGE_STYLE" props)) :null)
                               :bg (or (cdr (assoc "PS_BG" props)) :null)
                               :fg (or (cdr (assoc "PS_FG" props)) :null)
                               :line (line-number-at-pos))))
              (puthash raw-id title titles)
              (when prefix
                (push id (gethash (cons (current-buffer) raw-id) org-presi--sources)))
              (push (cons level id) stack)
              (push node nodes)
              (push node own)
              (when target
                (if (stringp target)
                    (plist-put node :embed (list :src elink :error target))
                  ;; The embed node shows the text of the target heading;
                  ;; its sub-headings become children of the embed node.
                  (pcase-let ((`(,sub ,subnotes ,tbody ,tbase)
                               (org-presi--embed-collect target id level order titles)))
                    (plist-put node :embed
                               (list :src (plist-get target :label)
                                     :error (pcase tbody
                                              (:cycle "Cycle: this content embeds itself")
                                              (:deep (format "Nesting too deep (max %d)"
                                                             org-presi-embed-max-depth))
                                              (_ :null))))
                    (when (stringp tbody)
                      (plist-put node :body tbody)
                      (plist-put node :base tbase)
                      ;; Links in the shown text lead to the embedded headings.
                      (let ((map (and sub (plist-get (car sub) :idmap))))
                        (when map
                          (plist-put node :innermap map)
                          (plist-put node :links
                                     (vconcat (plist-get node :links)
                                              (delq nil (mapcar (lambda (l) (gethash l map))
                                                                (org-presi--links tbody))))))))
                    (dolist (n sub) (push n nodes))
                    (setq notes (append subnotes notes)))))))))
        (outline-next-heading)))
    ;; Inside embedded content, ID links between its own headings must
    ;; point to the prefixed ids.
    (when prefix
      (let ((map (make-hash-table :test 'equal)))
        (dolist (n own)
          (let ((raw (substring (plist-get n :id) (length prefix))))
            (unless (string-prefix-p "@" raw) (puthash raw (plist-get n :id) map))))
        (dolist (n own)
          (plist-put n :links (vconcat (mapcar (lambda (l) (gethash l map l)) (plist-get n :links))))
          (plist-put n :idmap map))))
    (cons (nreverse nodes) notes)))

(defun org-presi--in-frame-p (node byid)
  "Non-nil if NODE lies inside a frame (one of its ancestors is a frame).
BYID maps node ids to node plists."
  (let ((p (plist-get node :parent)) found (seen 0))
    (while (and (stringp p) (not found) (< (cl-incf seen) 1000))
      (let ((pn (gethash p byid)))
        (setq found (equal (plist-get pn :type) "frame")
              p (plist-get pn :parent))))
    found))

(defun org-presi--collect ()
  "Return a list of node plists describing the current buffer."
  (clrhash org-presi--sources)
  (let* ((titles (make-hash-table :test 'equal))
         (r (org-with-wide-buffer
             (org-presi--walk (point-min) (point-max) nil 0 nil (list 0) titles)))
         (nodes (car r))
         (notes (reverse (cdr r))))
    ;; steps: not :hidden: nodes, nor the content of frames (shown with the frame)
    (let ((byid (make-hash-table :test 'equal)))
      (dolist (n nodes) (puthash (plist-get n :id) n byid))
      (setq org-presi--order
            (mapcar (lambda (n) (cons (plist-get n :id)
                                      (or (seq-contains-p (plist-get n :tags) "hidden")
                                          (org-presi--in-frame-p n byid))))
                    nodes)))
    (dolist (n nodes)
      (let* ((base (plist-get n :base))
             ;; an embed node shows the text of its target: use that map
             (map (or (plist-get n :innermap) (plist-get n :idmap)))
             (mine (seq-filter (lambda (c) (equal (car c) (plist-get n :id))) notes))
             (fix (lambda (html)
                    ;; links to headings of the same embedded content
                    (if (not map) html
                      (replace-regexp-in-string
                       "data-id=\"\\([^\"]+\\)\""
                       (lambda (m) (format "data-id=\"%s\""
                                           (org-html-encode-plain-text
                                            (gethash (match-string 1 m) map (match-string 1 m)))))
                       html t t)))))
        (plist-put n :titleHtml (funcall fix (org-presi--title-html (plist-get n :title) titles)))
        (plist-put n :html (if (equal (plist-get n :media) :null)
                               (funcall fix (org-presi--html (plist-get n :body) titles base))
                             ""))
        (plist-put n :notes (funcall fix (org-presi--html
                                          (mapconcat #'cadr mine "\n\n") titles
                                          (and mine (nth 2 (car mine))))))))
    ;; The editor receives the exact text (`:raw') as `body'.
    (mapcar (lambda (n)
              (let ((n (org-plist-delete n :body)))
                (setq n (plist-put n :body (plist-get n :raw)))
                (dolist (k '(:raw :base :idmap :innermap)) (setq n (org-plist-delete n k)))
                n))
            nodes)))

(defun org-presi--settings ()
  "Presentation-wide settings from the lines before the first heading.
Both `#+PROPERTY: PS_BG #1e2230' and `#+PS_BG: #1e2230' are accepted.
Returns a hash table mapping upper-case names (\"PS_BG\") to strings."
  (let ((h (make-hash-table :test 'equal))
        (case-fold-search t))
    (org-with-wide-buffer
     (goto-char (point-min))
     (let ((limit (save-excursion
                    (if (org-at-heading-p) (point)
                      (outline-next-heading) (point)))))
       (while (re-search-forward
               (concat "^[ \t]*#\\+\\(?:property:[ \t]+\\(ps_[a-z0-9_]+\\)"
                       "\\|\\(ps_[a-z0-9_]+\\):\\)[ \t]*\\(.*?\\)[ \t]*$")
               limit t)
         (puthash (upcase (or (match-string-no-properties 1)
                              (match-string-no-properties 2)))
                  (match-string-no-properties 3) h))))
    h))

(defun org-presi--state ()
  "The full presentation state as a plist ready for `json-serialize'."
  (with-current-buffer org-presi--buffer
    (let ((title (cadr (assoc "TITLE" (org-collect-keywords '("TITLE"))))))
      (list :type "state"
            :version (cl-incf org-presi--version)
            :file (buffer-name)
            :title (or title (buffer-name))
            :docTitle (or title :null)
            :settings (org-presi--settings)
            :acks org-presi--acks
            :nodes (vconcat (org-presi--collect))))))

;;;; Writing to the buffer

(defun org-presi--goto-id (id)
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

(defun org-presi--embedded-p (id)
  "Non-nil when node ID is embedded content of another file."
  (and (stringp id) (string-prefix-p "@@" id)))

(defun org-presi--inner-id (id)
  "The id of embedded node ID in its source file."
  (substring id (1+ (cl-position (aref org-presi--embed-sep 0) id :from-end t))))

(defun org-presi--locate (id)
  "Marker of the heading of node ID, in the presentation or an embedded file."
  (if (org-presi--embedded-p id)
      (let* ((i (cl-position (aref org-presi--embed-sep 0) id :from-end t))
             (em (and i (org-presi--locate (substring id 2 i))))
             (target (and em (with-current-buffer (marker-buffer em)
                               (org-with-wide-buffer
                                (goto-char em)
                                (let* ((b (org-presi--body-bounds))
                                       (l (org-presi--embed-link
                                           (string-trim (buffer-substring-no-properties (car b) (cdr b))))))
                                  (and l (org-presi--embed-resolve l))))))))
        (when (consp target)
          (with-current-buffer (plist-get target :buffer)
            (org-with-wide-buffer
             (when (org-presi--goto-id (org-presi--inner-id id)) (point-marker))))))
    (when (buffer-live-p org-presi--buffer)
      (with-current-buffer org-presi--buffer
        (org-with-wide-buffer (when (org-presi--goto-id id) (point-marker)))))))

(defun org-presi--id-at-point ()
  "Node id of the heading containing point, or nil."
  (save-excursion
    (unless (org-before-first-heading-p)
      (org-back-to-heading t)
      (while (and (member "notes" (org-get-tags nil t)) (org-up-heading-safe)))
      (or (org-entry-get nil "ID") (org-presi--fallback-id)))))

(defun org-presi--show-heading (id)
  "Move point in the presentation buffer and its windows to node ID."
  (let ((pos (org-with-wide-buffer (and (org-presi--goto-id id) (point)))))
    (when pos
      (setq org-presi--last-focus id)
      (when (or (< pos (point-min)) (> pos (point-max))) (widen))
      (goto-char pos)
      (if (fboundp 'org-fold-show-context)
          (org-fold-show-context 'org-goto)
        (with-no-warnings (org-show-context 'org-goto)))
      (dolist (w (get-buffer-window-list (current-buffer) nil t))
        (set-window-point w pos)))))

(defun org-presi--apply-op (op)
  "Apply the browser operation OP (a plist) to the presentation buffer."
  (let* ((kind (plist-get op :op))
         (id (plist-get op :id))
         (m (and (org-presi--embedded-p id) (org-presi--locate id))))
    (unless (buffer-live-p org-presi--buffer) (error "No presentation buffer"))
    (unless (stringp id) (error "Missing node id"))
    ;; Embedded content (from another file) can be moved, resized and
    ;; edited – written to its source buffer – but not restructured.
    (when (org-presi--embedded-p id)
      (unless m (error "Embedded node not found in its source file"))
      (when (member kind '("create" "delete" "move" "link" "unlink"))
        (error "Embedded content cannot be changed this way – edit it in %s"
               (buffer-name (marker-buffer m))))
      (setq id (org-presi--inner-id id)))
    (when (seq-some (lambda (k) (org-presi--embedded-p (plist-get op k))) '(:target :parent :after :before))
      (error "Embedded content (from another file) cannot be connected this way"))
    (with-current-buffer (if m (marker-buffer m) org-presi--buffer)
      (pcase kind
        ("transform"
         (org-with-wide-buffer
          (unless (org-presi--goto-id id) (error "Unknown node %s" id))
          (when (string-prefix-p "@" id) (org-id-get-create))
          (pcase-dolist (`(,key . ,prop) '((:x . "PS_X") (:y . "PS_Y")
                                           (:scale . "PS_SCALE") (:rot . "PS_ROT")
                                           (:w . "PS_W") (:h . "PS_H")))
            (let ((v (plist-get op key)))
              (when (numberp v)
                (let ((s (org-presi--fmt v)))
                  (unless (equal s (org-entry-get nil prop))
                    (org-entry-put nil prop s))))))))
        ("text"
         (org-with-wide-buffer
          (unless (org-presi--goto-id id) (error "Unknown node %s" id))
          (org-presi--replace-body (plist-get op :base) (plist-get op :body))))
        ("media-size"
         (org-with-wide-buffer
          (unless (org-presi--goto-id id) (error "Unknown node %s" id))
          (org-presi--set-media-width (plist-get op :index) (plist-get op :width))))
        ("title"
         (org-with-wide-buffer
          (unless (org-presi--goto-id id) (error "Unknown node %s" id))
          (let ((title (plist-get op :title)))
            (unless (equal (org-get-heading t t t t) (plist-get op :base))
              (error "Conflict: the heading was changed in Emacs in the meantime"))
            (unless (and (stringp title) (not (string-match-p "\n" title)))
              (error "Invalid heading"))
            (org-edit-headline title))))
        ("create" (org-with-wide-buffer (org-presi--create-node id op)))
        ("delete"
         (org-with-wide-buffer
          (unless (org-presi--goto-id id) (error "Unknown node %s" id))
          (unless (equal (org-get-heading t t t t) (plist-get op :base))
            (error "Conflict: the node was changed in Emacs in the meantime"))
          (let ((beg (line-beginning-position)))
            (org-end-of-subtree t t)
            (delete-region beg (point)))))
        ("link" (org-with-wide-buffer (org-presi--add-link id (plist-get op :target))))
        ("unlink"
         (org-with-wide-buffer
          (let ((target (plist-get op :target)))
            (unless (stringp target) (error "Missing target"))
            (unless (org-presi--goto-id id) (error "Unknown node %s" id))
            (pcase (plist-get op :how)
              ("hide" (org-presi--noedge-set target t))
              ("remove" (org-presi--remove-links target))
              (_ (error "Unknown unlink mode"))))))
        ("style"
         (org-with-wide-buffer
          (unless (org-presi--goto-id id) (error "Unknown node %s" id))
          (let ((style (plist-get op :style)))
            (unless (member style '("arrow" "dashed" "curve" "line")) (error "Unknown style %s" style))
            (org-entry-put nil "PS_EDGE_STYLE" style))))
        ("colors"
         ;; PS_BG / PS_FG of a node; an empty string removes the property
         (org-with-wide-buffer
          (unless (org-presi--goto-id id) (error "Unknown node %s" id))
          (pcase-dolist (`(,key . ,prop) '((:bg . "PS_BG") (:fg . "PS_FG")))
            (let ((v (plist-get op key)))
              (when (stringp v)
                (setq v (string-trim v))
                (cond ((string-empty-p v) (org-entry-delete nil prop))
                      ((string-match-p "\\`[#a-zA-Z0-9(),.%/ -]+\\'" v)
                       (unless (equal v (org-entry-get nil prop))
                         (org-entry-put nil prop v)))
                      (t (error "Invalid color %s" v))))))))
        ("tag"
         (org-with-wide-buffer
          (unless (org-presi--goto-id id) (error "Unknown node %s" id))
          (let ((tag (plist-get op :tag)))
            (unless (member tag '("nocable" "noedges" "hidden" "frame")) (error "Unknown tag %s" tag))
            (org-toggle-tag tag (if (plist-get op :on) 'on 'off)))))
        ("move" (org-with-wide-buffer (org-presi--move-node id op)))
        ("goto" (org-presi--show-heading id))
        ("layout"
         (let ((req (plist-get op :request)))
           ;; A request from Emacs is answered by every open tab: apply it once.
           (unless (and (numberp req) (memql req org-presi--arrange-done))
             (when (numberp req) (push req org-presi--arrange-done))
             (org-presi--apply-layout (plist-get op :positions)))))
        (_ (error "Unknown operation %S" kind))))))

(defun org-presi--apply-layout (positions)
  "Write PS_X / PS_Y from POSITIONS, a sequence of plists (:id :x :y).
All changes form one undo step."
  (let ((group (prepare-change-group)))
    (activate-change-group group)
    (unwind-protect
        (org-with-wide-buffer
         (seq-doseq (p positions)
           (let* ((id (plist-get p :id))
                  ;; embedded nodes are written to their source file
                  (m (if (org-presi--embedded-p id) (org-presi--locate id)
                       (and (stringp id) (org-presi--goto-id id) (point-marker)))))
             (when m
               (with-current-buffer (marker-buffer m)
                 (org-with-wide-buffer
                  (goto-char m)
                  (when (string-prefix-p "@" (if (org-presi--embedded-p id) (org-presi--inner-id id) id))
                    (org-id-get-create))
                  (pcase-dolist (`(,key . ,prop) '((:x . "PS_X") (:y . "PS_Y")))
                    (let ((v (plist-get p key)))
                      (when (numberp v)
                        (let ((s (org-presi--fmt v)))
                          (unless (equal s (org-entry-get nil prop))
                            (org-entry-put nil prop s))))))))))))
      (undo-amalgamate-change-group group)
      (accept-change-group group))))

;;;###autoload
(defun org-presi-arrange ()
  "Lay out all nodes of the presentation as a tree without overlaps.
Every node is placed above its children, the children in a row below
it in Org order.  The browser computes it (it knows the sizes of the
nodes) and writes PS_X / PS_Y of all nodes back; one `undo' reverts it."
  (interactive)
  (unless org-presi--clients
    (user-error "No browser is connected (M-x org-presi-mode)"))
  ;; Every open tab computes the layout; only the first answer carrying
  ;; this request's number is written (see `org-presi--arrange-done').
  (org-presi--send-to-clients
   (org-presi--event (list :type "arrange" :request (cl-incf org-presi--arrange-request))))
  (message "org-presi: arranging nodes…"))

(defun org-presi--noedge-set (target hide)
  "Add (HIDE non-nil) or remove TARGET in PS_NOEDGE of the heading at point."
  (let* ((ids (split-string (or (org-entry-get nil "PS_NOEDGE") "")))
         (ids (if hide (cl-adjoin target ids :test #'equal) (remove target ids))))
    (if ids (org-entry-put nil "PS_NOEDGE" (string-join ids " "))
      (org-entry-delete nil "PS_NOEDGE"))))

(defun org-presi--prop-links ()
  "IDs in the PS_LINKS property of the heading at point."
  (split-string (or (org-entry-get nil "PS_LINKS") "")))

(defun org-presi--prop-links-set (target add)
  "Add (ADD non-nil) or remove TARGET in PS_LINKS of the heading at point."
  (let* ((ids (remove target (org-presi--prop-links)))
         (ids (if add (append ids (list target)) ids)))
    (if ids (org-entry-put nil "PS_LINKS" (string-join ids " "))
      (when (org-entry-get nil "PS_LINKS") (org-entry-delete nil "PS_LINKS")))))

(defun org-presi--add-link (id target)
  "Link node ID to node TARGET.
A text node gets the link at the end of its text.  The text of a media
node (image, video, PDF, web page) must stay a single link, so there the
link goes to the PS_LINKS property.  When the link exists already but its
edge is hidden, show it again."
  (unless (stringp target) (error "Missing target"))
  (unless (org-presi--goto-id target) (error "Unknown node %s" target))
  (let* ((tid (org-id-get-create))
         (title (org-get-heading t t t t))
         (link (format "[[id:%s][%s]]" tid (replace-regexp-in-string "[][]" "" title))))
    (unless (org-presi--goto-id id) (error "Unknown node %s" id))
    (when (equal (org-entry-get nil "ID") tid) (error "A node cannot link to itself"))
    (let* ((bounds (org-presi--body-bounds))
           (beg (car bounds)) (end (cdr bounds))
           (body (buffer-substring-no-properties beg end)))
      (cond
       ((or (string-match-p (regexp-quote (concat "[[id:" tid "]")) body)
            (member tid (org-presi--prop-links)))
        (org-presi--noedge-set tid nil))
       ((org-presi--media (string-trim body))
        (org-presi--prop-links-set tid t))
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

(defun org-presi--remove-links (target)
  "In the text of the heading at point, turn links to TARGET into plain text."
  (let* ((bounds (org-presi--body-bounds))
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
    (org-presi--prop-links-set target nil)
    (org-presi--noedge-set target nil)
    (set-marker end nil)))

(defun org-presi--move-node (id op)
  "Move the subtree of node ID under `:parent' of OP (nil = top level).
With `:before' or `:after' (a node id) it goes right before or after that
heading instead, at its level (reordering, e.g. inside a frame).
The new position, scale and rotation in OP are written to the moved heading."
  (let ((parent (plist-get op :parent))
        (sibling (or (plist-get op :before) (plist-get op :after)))
        (before (stringp (plist-get op :before))))
    (unless (org-presi--goto-id id) (error "Unknown node %s" id))
    (unless (equal (org-get-heading t t t t) (plist-get op :base))
      (error "Conflict: the node was changed in Emacs in the meantime"))
    (let* ((real-id (org-id-get-create))
           (beg (line-beginning-position))
           (end (save-excursion (org-end-of-subtree t t) (point)))
           level tree)
      (cond
       ((stringp sibling)
        (unless (org-presi--goto-id sibling) (error "Unknown node %s" sibling))
        (when (and (>= (point) beg) (< (point) end))
          (error "A node cannot be moved next to itself or into its own subtree"))
        (setq sibling (org-id-get-create))
        (setq level (org-current-level)))
       ((stringp parent)
        (unless (org-presi--goto-id parent) (error "Unknown node %s" parent))
        (when (and (>= (point) beg) (< (point) end))
          (error "A node cannot be moved into its own subtree"))
        ;; make the parent addressable after the cut
        (setq parent (org-id-get-create))
        (setq level (1+ (org-current-level)))))
      ;; Recompute: adding an ID above may have shifted the subtree.
      (org-presi--goto-id real-id)
      (setq beg (line-beginning-position)
            end (save-excursion (org-end-of-subtree t t) (point))
            tree (buffer-substring beg end))
      (unless (string-suffix-p "\n" tree) (setq tree (concat tree "\n")))
      (delete-region beg end)
      (cond
       ((stringp sibling)
        (org-presi--goto-id sibling)
        (if before (beginning-of-line) (org-end-of-subtree t t)))
       ((stringp parent)
        (org-presi--goto-id parent) (org-end-of-subtree t t))
       (t (goto-char (point-max))
          (setq level 1)))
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
    (pcase-dolist (`(,key . ,prop) '((:x . "PS_X") (:y . "PS_Y") (:scale . "PS_SCALE") (:rot . "PS_ROT")))
      (let ((v (plist-get op key)))
        (cond ((numberp v) (org-entry-put nil prop (org-presi--fmt v)))
              ((and (eq key :scale) (plist-member op :scale)) (org-entry-delete nil prop))
              ((and (eq key :rot) (plist-member op :rot)) (org-entry-delete nil prop)))))))

(defun org-presi--create-node (id op)
  "Insert a new heading with ID described by OP.
OP may name `:parent' (new last child), `:after' (new next sibling) or
neither (new top-level heading at the end of the buffer)."
  (let ((parent (plist-get op :parent))
        (after (plist-get op :after))
        (title (string-trim (replace-regexp-in-string "[\n\r]+" " " (or (plist-get op :title) ""))))
        level)
    (unless (string-match-p "\\`[A-Za-z0-9_-]\\{6,64\\}\\'" id) (error "Invalid ID %s" id))
    (when (org-find-entry-with-id id) (error "ID %s already exists" id))
    (when (string-empty-p title) (setq title "New node"))
    (cond
     ((stringp after)
      (unless (org-presi--goto-id after) (error "Unknown node %s" after))
      (setq level (org-current-level))
      (org-end-of-subtree t t))
     ((stringp parent)
      (unless (org-presi--goto-id parent) (error "Unknown node %s" parent))
      (setq level (1+ (org-current-level)))
      (org-end-of-subtree t t))
     (t (goto-char (point-max)) (setq level 1)))
    (unless (bolp) (insert "\n"))
    (insert (make-string level ?*) " " title "\n")
    (forward-line -1)
    (org-entry-put nil "ID" id)
    (pcase-dolist (`(,key . ,prop) '((:x . "PS_X") (:y . "PS_Y") (:scale . "PS_SCALE")))
      (let ((v (plist-get op key)))
        (when (numberp v) (org-entry-put nil prop (org-presi--fmt v)))))))

(defun org-presi--replace-body (base body)
  "Replace the text of the heading at point with BODY.
BASE is the text the browser started editing from; when the buffer no
longer contains it, signal a conflict instead of overwriting.  Blank
lines before and after the text and sub-headings are left untouched."
  (unless (and (stringp base) (stringp body)) (error "Missing body"))
  (let* ((bounds (org-presi--body-bounds))
         (beg (car bounds)) (end (cdr bounds))
         (current (buffer-substring-no-properties beg end)))
    (unless (equal current base)
      (error "Conflict: the node text was changed in Emacs in the meantime"))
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

(defun org-presi--event (data)
  "Encode plist DATA as one SSE event."
  (encode-coding-string (concat "data: " (json-serialize data) "\n\n") 'utf-8))

(defun org-presi--send-to-clients (bytes)
  "Send BYTES to every SSE client, dropping dead ones."
  (dolist (p org-presi--clients)
    (condition-case nil
        (process-send-string p bytes)
      (error (setq org-presi--clients (delq p org-presi--clients))))))

(defun org-presi--broadcast-state ()
  "Send the current state to all clients."
  (setq org-presi--timer nil)
  (when (and org-presi--clients (buffer-live-p org-presi--buffer))
    (org-presi--send-to-clients (org-presi--event (org-presi--state)))))

(defun org-presi--schedule-broadcast (&rest _)
  "Broadcast the state shortly, coalescing rapid changes."
  (when (timerp org-presi--timer) (cancel-timer org-presi--timer))
  (setq org-presi--timer (run-with-timer 0.25 nil #'org-presi--broadcast-state)))

(defun org-presi--source-nodes ()
  "Ids of the nodes showing the heading at point of an embedded file."
  (let ((inner (ignore-errors (org-presi--id-at-point))))
    (and inner (reverse (gethash (cons (current-buffer) inner) org-presi--sources)))))

(defun org-presi--nearest (ids)
  "The one of IDS (one heading embedded several times) closest to the last focus."
  (let ((last org-presi--last-focus)
        (sep (aref org-presi--embed-sep 0)))
    (or (car (member last ids))
        (and (stringp last)
             (or
              ;; content of the embed node we come from
              (seq-find (lambda (id) (string-prefix-p (concat "@@" last org-presi--embed-sep) id)) ids)
              ;; the embed node whose content we come from
              (seq-find (lambda (id) (string-prefix-p (concat "@@" id org-presi--embed-sep) last)) ids)
              ;; the same embedded content as the last node
              (and (org-presi--embedded-p last)
                   (let ((p (substring last 0 (1+ (cl-position sep last :from-end t)))))
                     (seq-find (lambda (id) (string-prefix-p p id)) ids)))))
        (car ids))))

(defun org-presi--node-at-point ()
  "Node id of point, in the presentation or in an embedded file, or nil."
  (if (eq (current-buffer) org-presi--buffer)
      (ignore-errors (org-presi--id-at-point))
    (let ((ids (org-presi--source-nodes)))
      (and ids (org-presi--nearest ids)))))

(defun org-presi--send-focus (id)
  "Remember ID as focused and tell the browser."
  (setq org-presi--last-focus id)
  (when org-presi--clients
    (org-presi--send-to-clients (org-presi--event (list :type "focus" :id id)))))

(defun org-presi--post-command ()
  "Tell the browser which node point is in."
  (when (and org-presi--clients (not (eq (current-buffer) org-presi--buffer)))
    ;; An embedded file: focus the node showing the heading at point.
    (let ((id (org-presi--node-at-point)))
      (when (and id (not (equal id org-presi--last-focus)))
        (org-presi--send-focus id))))
  (when (and org-presi--clients (eq (current-buffer) org-presi--buffer))
    (if (ignore-errors (org-before-first-heading-p))
        ;; In the file header (#+TITLE …): show the whole presentation.
        (unless (eq org-presi--last-focus :overview)
          (setq org-presi--last-focus :overview)
          (org-presi--send-to-clients (org-presi--event '(:type "overview"))))
      (let ((id (ignore-errors (org-presi--id-at-point))))
        (when (and id (not (equal id org-presi--last-focus)))
          (setq org-presi--last-focus id)
          (org-presi--send-to-clients (org-presi--event (list :type "focus" :id id))))))))

(defun org-presi--ping ()
  "Keep SSE connections alive."
  (org-presi--send-to-clients ": ping\n\n"))

;;;; Board: a blank screen to write on

(defvar org-presi--board nil
  "Text shown on the board covering the presentation, or nil when it is off.")
(defvar org-presi--board-caret 0 "Cursor position (in characters) in the board text.")
(defvar org-presi--board-history nil "Minibuffer history of board texts (M-p / M-n).")

(defcustom org-presi-board-blink 1.1
  "Blink period of the cursor on the board in seconds (one on + off cycle).
0 or nil: the cursor does not blink.  The cursor appears only after the
first character is typed."
  :type '(choice (number :tag "Seconds") (const :tag "No blinking" nil)))

(defvar org-presi-board-map
  (let ((m (make-sparse-keymap)))
    (set-keymap-parent m minibuffer-local-map)
    (define-key m (kbd "C-k .") #'exit-minibuffer)
    (define-key m (kbd "C-k C-k") #'kill-line)
    (define-key m (kbd "RET") #'newline)
    m)
  "Minibuffer keymap of `org-presi-board'.
\\`C-k .' returns to the presentation, \\`RET' starts a new line and
\\`C-k C-k' does what \\`C-k' normally does.")

(defun org-presi--board-event ()
  "SSE event describing the board."
  (org-presi--event (list :type "board"
                          :on (if org-presi--board t :false)
                          :text (or org-presi--board "")
                          :caret org-presi--board-caret
                          :blink (if (numberp org-presi-board-blink)
                                     (max 0 org-presi-board-blink)
                                   0))))

(defun org-presi--board-update ()
  "Send the minibuffer text and cursor to the board (in `post-command-hook')."
  (let ((text (minibuffer-contents-no-properties))
        (caret (max 0 (- (point) (minibuffer-prompt-end)))))
    (unless (and (equal text org-presi--board) (eql caret org-presi--board-caret))
      (setq org-presi--board text org-presi--board-caret caret)
      (org-presi--send-to-clients (org-presi--board-event)))))

;;;###autoload
(defun org-presi-board ()
  "Cover the presentation with a blank board and write on it.
The browser shows only the background colour of the theme (no grid).
What you type in the minibuffer appears on the board in a large font
that shrinks as the text grows.  \\`RET' starts a new line, \\`M-p'
brings back an earlier board.  \\`C-k .' (or \\`C-g') returns to the
presentation exactly where it was."
  (interactive)
  (unless (process-live-p org-presi--server)
    (user-error "org-presi is not running (M-x org-presi-mode)"))
  (unwind-protect
      (progn
        (setq org-presi--board "" org-presi--board-caret 0)
        (org-presi--send-to-clients (org-presi--board-event))
        (minibuffer-with-setup-hook
            (lambda () (add-hook 'post-command-hook #'org-presi--board-update nil t))
          (condition-case nil
              (read-from-minibuffer "Board (C-k . back): " nil org-presi-board-map
                                    nil 'org-presi--board-history)
            (quit nil))))
    (setq org-presi--board nil org-presi--board-caret 0)
    (org-presi--send-to-clients (org-presi--board-event))))

;;;; Walking the presentation from Emacs

(defun org-presi--step (delta)
  "Move point DELTA nodes forward in presentation order and focus that node.
Embedded nodes are visited in their own files.  :hidden: nodes are skipped."
  (unless (buffer-live-p org-presi--buffer)
    (user-error "org-presi is not running (M-x org-presi-mode)"))
  (unless org-presi--order
    (with-current-buffer org-presi--buffer (org-presi--collect)))
  (let* ((order (vconcat org-presi--order))
         (cur (or (and (eq (current-buffer) org-presi--buffer)
                       (ignore-errors (org-before-first-heading-p))
                       :header)
                  (org-presi--node-at-point)
                  org-presi--last-focus))
         (i (and (stringp cur) (cl-position cur order :key #'car :test #'equal)))
         ;; from the file header the presentation starts at its beginning
         (j (cond (i) ((or (eq cur :header) (> delta 0)) -1) (t (length order))))
         (left (abs delta)))
    ;; walk DELTA visible nodes from the current one
    (while (and (> left 0)
                (progn (setq j (+ j (cl-signum delta)))
                       (and (>= j 0) (< j (length order)))))
      (unless (cdr (aref order j)) (cl-decf left)))
    (if (or (< j 0) (>= j (length order)))
        (message "org-presi: %s of the presentation" (if (> delta 0) "end" "start"))
      (let* ((id (car (aref order j)))
             (m (org-presi--locate id)))
        (unless m (user-error "Node not found (did the file change?)"))
        (pop-to-buffer-same-window (marker-buffer m))
        (when (or (< m (point-min)) (> m (point-max))) (widen))
        (goto-char m)
        (if (fboundp 'org-fold-show-context)
            (org-fold-show-context 'org-goto)
          (with-no-warnings (org-show-context 'org-goto)))
        (org-presi--send-focus id)))))

;;;###autoload
(defun org-presi-next (&optional n)
  "Go to the next node of the presentation (N nodes forward).
Point moves to its heading, also into the file of embedded content,
and the browser focuses the node."
  (interactive "p")
  (org-presi--step (or n 1)))

;;;###autoload
(defun org-presi-prev (&optional n)
  "Go to the previous node of the presentation (N nodes back)."
  (interactive "p")
  (org-presi--step (- (or n 1))))

;;;; Browser mode (edit / presentation)

(defun org-presi--send-view (mode)
  "Ask the browser to switch to MODE: \"edit\", \"present\" or \"toggle\"."
  (unless org-presi--clients
    (user-error "No browser is connected (M-x org-presi-mode)"))
  (org-presi--send-to-clients (org-presi--event (list :type "mode" :mode mode))))

;;;###autoload
(defun org-presi-toggle-view ()
  "Switch the browser between editing and presenting."
  (interactive)
  (org-presi--send-view "toggle")
  (message "org-presi: toggling mode"))

;;;###autoload
(defun org-presi-present ()
  "Switch the browser to presentation mode.
The presentation starts at the heading point is in (the overview when
point is in the file header)."
  (interactive)
  (org-presi--send-view "present")
  (message "org-presi: presentation"))

;;;###autoload
(defun org-presi-edit ()
  "Switch the browser to editing mode."
  (interactive)
  (org-presi--send-view "edit")
  (message "org-presi: editing"))

;;;; Linking from Emacs

(defun org-presi--node-candidates ()
  "Alist (\"Outline / path\" . MARKER) of the headings that are nodes.
Speaker notes (:notes: and below) are left out."
  (let (res)
    (org-with-wide-buffer
     (org-map-entries
      (lambda ()
        (unless (save-excursion
                  (cl-loop do (when (member "notes" (org-get-tags nil t)) (cl-return t))
                           while (org-up-heading-safe)))
          (push (cons (mapconcat #'identity (org-get-outline-path t) " / ")
                      (point-marker))
                res)))))
    (nreverse res)))

;;;###autoload
(defun org-presi-link (target)
  "Link the heading at point to the heading at marker TARGET.
Interactively TARGET is chosen with completion from all headings.  The
link is drawn as an edge in the presentation: in a text node it is
appended to the text, in a media node (image, video, PDF, web page)
it goes to the PS_LINKS property."
  (interactive
   (progn
     (unless (derived-mode-p 'org-mode) (user-error "Not an Org buffer"))
     (when (org-before-first-heading-p) (user-error "Point is not in a heading"))
     (let* ((cands (org-presi--node-candidates))
            (here (save-excursion (org-back-to-heading t)
                                  (mapconcat #'identity (org-get-outline-path t) " / ")))
            (cands (cl-remove here cands :key #'car :test #'equal))
            (pick (completing-read (format "Link “%s” to: " here) cands nil t)))
       (list (cdr (assoc pick cands))))))
  (let ((tid (org-with-point-at target (org-id-get-create)))
        (sid (save-excursion
               (org-back-to-heading t)
               (while (and (member "notes" (org-get-tags nil t)) (org-up-heading-safe)))
               (org-id-get-create))))
    (save-excursion
      (org-with-wide-buffer (org-presi--add-link sid tid)))
    (message "org-presi: linked to “%s”"
             (org-with-point-at target (org-get-heading t t t t)))))

;;;; Themes

(defconst org-presi-themes
  '("paper" "minimal" "dark" "blueprint" "brutal" "glass" "chalk")
  "Themes known to the web app (see the end of web/src/style.css).")

(defun org-presi--theme-buffer ()
  "The Org buffer whose theme is changed."
  (cond ((derived-mode-p 'org-mode) (current-buffer))
        ((buffer-live-p org-presi--buffer) org-presi--buffer)
        (t (user-error "Not an Org buffer and org-presi is not running"))))

(defun org-presi-current-theme ()
  "Theme of the current presentation (PS_THEME), \"paper\" when unset."
  (with-current-buffer (org-presi--theme-buffer)
    (let ((v (gethash "PS_THEME" (org-presi--settings))))
      (if (or (null v) (string-empty-p v)) "paper" (downcase v)))))

;;;###autoload
(defun org-presi-set-theme (theme)
  "Set the theme of the presentation to THEME.
Rewrites the PS_THEME line in the file header (or adds `#+PS_THEME:'
after the header keywords); the browser switches at once.  Like every
change it only modifies the buffer, saving is up to you."
  (interactive
   (list (completing-read (format "Theme (currently %s): " (org-presi-current-theme))
                          org-presi-themes nil t nil nil (org-presi-current-theme))))
  (with-current-buffer (org-presi--theme-buffer)
    (org-with-wide-buffer
     (goto-char (point-min))
     (let ((limit (save-excursion
                    (if (org-at-heading-p) (point) (outline-next-heading) (point))))
           (case-fold-search t))
       (if (re-search-forward
            "^[ \t]*#\\+\\(?:property:[ \t]+ps_theme[ \t]\\|ps_theme:\\)[ \t]*\\(.*?\\)[ \t]*$"
            limit t)
           (unless (equal (match-string 1) theme)
             (replace-match theme t t nil 1))
         ;; No theme yet: a new line after the last header keyword.
         (let ((pos (point-min)))
           (goto-char (point-min))
           (while (re-search-forward "^[ \t]*#\\+.*$" limit t)
             (setq pos (match-end 0)))
           (goto-char pos)
           (cond ((= pos (point-min)))
                 ((eobp) (insert "\n"))
                 (t (forward-line 1)))
           (insert "#+PS_THEME: " theme "\n"))))))
  (message "org-presi: theme %s" theme))

;;;###autoload
(defun org-presi-cycle-theme (&optional backward)
  "Switch to the next theme in `org-presi-themes' (previous with BACKWARD).
Interactively, a prefix argument goes backward."
  (interactive "P")
  (let* ((i (or (cl-position (org-presi-current-theme) org-presi-themes :test #'equal) 0))
         (n (length org-presi-themes)))
    (org-presi-set-theme (nth (mod (+ i (if backward -1 1)) n) org-presi-themes))))

;;;; HTTP server

(defun org-presi--send (proc status type body)
  "Send a complete HTTP response and close PROC."
  (let ((bytes (if (multibyte-string-p body) (encode-coding-string body 'utf-8) body)))
    (process-send-string
     proc (format "HTTP/1.1 %d %s\r\nContent-Type: %s\r\nContent-Length: %d\r\nCache-Control: no-store\r\nConnection: close\r\n\r\n"
                  status (pcase status (200 "OK") (400 "Bad Request") (404 "Not Found") (_ "Error"))
                  type (length bytes)))
    (process-send-string proc bytes)
    (process-send-eof proc)))

(defun org-presi--send-file (proc file)
  "Send FILE to PROC, or a 404."
  (if (not (file-regular-p file))
      (org-presi--send proc 404 "text/plain" "Not found")
    (org-presi--send
     proc 200
     (or (cdr (assoc (downcase (or (file-name-extension file) "")) org-presi--mime-types))
         "application/octet-stream")
     (with-temp-buffer
       (set-buffer-multibyte nil)
       (insert-file-contents-literally file)
       (buffer-string)))))

(defun org-presi--media-file-p (file)
  "Non-nil when FILE has an extension the server may serve from disk."
  (member (downcase (or (file-name-extension file) "")) org-presi--media-extensions))

(defun org-presi--route (proc method path body)
  "Answer request METHOD PATH with BODY on PROC."
  (let ((path (decode-coding-string (url-unhex-string (car (split-string path "?"))) 'utf-8)))
    (cond
     ((and (equal method "GET") (equal path "/api/events"))
      (process-send-string
       proc "HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\nCache-Control: no-cache\r\nConnection: keep-alive\r\n\r\n")
      (push proc org-presi--clients)
      (when (buffer-live-p org-presi--buffer)
        (process-send-string proc (org-presi--event (org-presi--state))))
      (when org-presi--board
        (process-send-string proc (org-presi--board-event))))
     ((and (equal method "GET") (equal path "/api/state"))
      (org-presi--send proc 200 "application/json" (json-serialize (org-presi--state))))
     ((and (equal method "POST") (equal path "/api/op"))
      (let* ((op (json-parse-string body :object-type 'plist :null-object nil :false-object nil))
             (client (plist-get op :client))
             (seq (plist-get op :seq)))
        (org-presi--apply-op op)
        (when (and (stringp client) (numberp seq))
          (puthash client seq org-presi--acks)
          (org-presi--schedule-broadcast))
        (org-presi--send proc 200 "application/json" "{\"ok\":true}")))
     ((and (equal method "GET") (string-prefix-p "/file/" path))
      (let ((file (substring path 6)))
        (if (org-presi--media-file-p file)
            (org-presi--send-file proc file)
          (org-presi--send proc 404 "text/plain" "Not found"))))
     ((equal method "GET")
      (let* ((web (file-name-as-directory (expand-file-name org-presi-web-dir)))
             (rel (if (equal path "/") "index.html" (substring path 1)))
             (file (expand-file-name rel web))
             (dir (and (buffer-live-p org-presi--buffer)
                       (with-current-buffer org-presi--buffer default-directory))))
        (cond ((and (string-prefix-p web file) (file-regular-p file))
               (org-presi--send-file proc file))
              ;; Relative media referenced from the Org file (e.g. inline images).
              ((and dir (org-presi--media-file-p rel))
               (org-presi--send-file proc (expand-file-name rel dir)))
              (t (org-presi--send proc 404 "text/plain" "Not found")))))
     (t (org-presi--send proc 404 "text/plain" "Not found")))))

(defun org-presi--filter (proc chunk)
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
              (org-presi--route proc (nth 0 req) (or (nth 1 req) "/")
                                (decode-coding-string body 'utf-8))
            (error
             (message "org-presi: %s" (error-message-string err))
             (ignore-errors
               (org-presi--send proc 400 "text/plain; charset=utf-8"
                                (error-message-string err))))))))))

(defun org-presi--sentinel (proc _event)
  "Forget PROC once it is closed."
  (unless (process-live-p proc)
    (setq org-presi--clients (delq proc org-presi--clients))))

(defun org-presi--start-server ()
  "Start the HTTP server unless it is running."
  (unless (process-live-p org-presi--server)
    (setq org-presi--server
          (make-network-process
           :name "org-presi" :server t :host 'local :family 'ipv4
           :service org-presi-port :noquery t :coding 'binary
           :filter #'org-presi--filter :sentinel #'org-presi--sentinel))
    (setq org-presi--ping-timer (run-with-timer 20 20 #'org-presi--ping))))

(defun org-presi-stop-server ()
  "Stop the server and disconnect all browsers."
  (interactive)
  (dolist (p org-presi--clients) (ignore-errors (delete-process p)))
  (setq org-presi--clients nil)
  (when (timerp org-presi--ping-timer) (cancel-timer org-presi--ping-timer))
  (when (timerp org-presi--timer) (cancel-timer org-presi--timer))
  (when (process-live-p org-presi--server) (delete-process org-presi--server))
  (setq org-presi--server nil org-presi--ping-timer nil org-presi--timer nil))

;;;; Minor mode

(defun org-presi--kill-buffer ()
  "Turn the mode off when the presented buffer dies."
  (org-presi-mode -1))

(defconst org-presi--old-names-re
  "^\\([ \t]*\\(?::\\|#\\+\\(?:property:[ \t]+\\)?\\)\\)\\(pz_\\)[a-z0-9_]+"
  "Properties and settings with the old PS_ prefix (now PS_).")

(defun org-presi--old-names-p ()
  "Non-nil if the buffer still uses PS_* properties or settings."
  (save-excursion
    (save-restriction
      (widen)
      (goto-char (point-min))
      (let ((case-fold-search t))
        (re-search-forward org-presi--old-names-re nil t)))))

;;;###autoload
(defun org-presi-migrate-properties ()
  "Rename the old PS_* properties and settings of the buffer to PS_*.
Covers :PS_X: and the like in property drawers, #+PROPERTY: PS_… and
#+PS_…: lines.  Only the buffer changes; save it yourself."
  (interactive)
  (let ((n 0))
    (save-excursion
      (save-restriction
        (widen)
        (goto-char (point-min))
        (let ((case-fold-search t))
          (while (re-search-forward org-presi--old-names-re nil t)
            (replace-match (if (equal (match-string 2) "pz_") "ps_" "PS_") t t nil 2)
            (cl-incf n)))))
    (message "org-presi: %d PS_* name%s renamed to PS_*" n (if (= n 1) "" "s"))))

;;;###autoload
(define-minor-mode org-presi-mode
  "Present the current Org buffer as a zoomable canvas in the browser."
  :lighter " Presi"
  (if org-presi-mode
      (progn
        (unless (derived-mode-p 'org-mode)
          (setq org-presi-mode nil)
          (user-error "org-presi-mode works only in Org buffers"))
        (when (and (buffer-live-p org-presi--buffer)
                   (not (eq org-presi--buffer (current-buffer))))
          (with-current-buffer org-presi--buffer (org-presi-mode -1)))
        (setq org-presi--buffer (current-buffer))
        (clrhash org-presi--html-cache)
        (add-hook 'after-change-functions #'org-presi--schedule-broadcast nil t)
        (add-hook 'post-command-hook #'org-presi--post-command nil t)
        (add-hook 'kill-buffer-hook #'org-presi--kill-buffer nil t)
        (org-presi--start-server)
        (org-presi--schedule-broadcast)
        (when org-presi-open-browser (browse-url (org-presi-url)))
        (if (org-presi--old-names-p)
            (message "org-presi: %s – this file uses the old PS_* names, run M-x org-presi-migrate-properties"
                     (org-presi-url))
          (message "org-presi: %s" (org-presi-url))))
    (remove-hook 'after-change-functions #'org-presi--schedule-broadcast t)
    (org-presi--embed-unwatch)
    (remove-hook 'post-command-hook #'org-presi--post-command t)
    (remove-hook 'kill-buffer-hook #'org-presi--kill-buffer t)
    (when (eq org-presi--buffer (current-buffer))
      (setq org-presi--buffer nil)
      (org-presi-stop-server))))

;;;###autoload
(defun org-presi-open ()
  "Open the presentation in the browser."
  (interactive)
  (browse-url (org-presi-url)))

;;;; Previews in ordinary Org export (PDF, HTML, ODT …)

(defcustom org-presi-export-previews t
  "Non-nil: exporting any Org file shows what a presentation shows.
Before the export (in its copy of the buffer, the file is not changed)
a heading whose text is a single link becomes:
- video (file, YouTube, Vimeo): a frame of the video and the link,
- PDF / book: the picture of its page and the link,
- web page: its screenshot and the link,
- a heading or file embedded from another Org file: its content.
For LaTeX / PDF also SVG, WebP, GIF and web images are turned into PNG."
  :type 'boolean)

(defcustom org-presi-export-cache-dir
  (expand-file-name "org-presi-export" temporary-file-directory)
  "Where pictures made for ordinary Org export are kept."
  :type 'directory)

(defun org-presi--run (timeout program &rest args)
  "Run PROGRAM with ARGS for at most TIMEOUT seconds; non-nil on success."
  (when (executable-find program)
    (let ((p (apply #'start-process "org-presi-preview" nil program args))
          (end (+ (float-time) timeout)))
      (while (and (process-live-p p) (< (float-time) end))
        (accept-process-output p 0.1))
      (if (process-live-p p)
          (progn (delete-process p) nil)
        (zerop (process-exit-status p))))))

(defun org-presi--cache-file (key ext)
  "File in `org-presi-export-cache-dir' named after KEY, with extension EXT."
  (make-directory org-presi-export-cache-dir t)
  (expand-file-name (concat (md5 key) "." ext) org-presi-export-cache-dir))

(defun org-presi--local-key (file)
  "Cache key for local FILE: its name and modification time."
  (format "%s %s" file (file-attribute-modification-time (file-attributes file))))

(defun org-presi--download (url)
  "Local copy of URL (cached), or nil."
  (let ((out (org-presi--cache-file url (or (file-name-extension
                                              (car (split-string (url-file-nondirectory url) "[?#]")))
                                             "bin"))))
    (if (and (file-exists-p out) (> (file-attribute-size (file-attributes out)) 0)) out
      (and (org-presi--run 30 "curl" "-sfL" "--max-time" "25" "-o" out url)
           (file-exists-p out) out))))

(defun org-presi--to-png (file)
  "FILE as a PNG LaTeX can include (cached), or nil."
  (let ((out (org-presi--cache-file (org-presi--local-key file) "png")))
    (if (file-exists-p out) out
      (and (if (equal (downcase (or (file-name-extension file) "")) "svg")
               (or (org-presi--run 30 "rsvg-convert" "-w" "1600" "-o" out file)
                   (org-presi--run 30 "magick" "-density" "150" file out)
                   (org-presi--run 60 "inkscape" file "--export-type=png"
                                   (concat "--export-filename=" out)))
             (or (org-presi--run 30 "magick" (concat file "[0]") out)
                 (org-presi--run 30 "ffmpeg" "-y" "-loglevel" "error" "-i" file "-frames:v" "1" out)))
           (file-exists-p out) out))))

(defun org-presi--video-frame (input)
  "A frame of video INPUT (a file or URL) as PNG (cached), or nil."
  (let ((out (org-presi--cache-file (if (file-exists-p input) (org-presi--local-key input) input)
                                    "png")))
    (if (file-exists-p out) out
      (and (or (org-presi--run 60 "ffmpeg" "-y" "-loglevel" "error" "-ss" "1" "-i" input
                               "-frames:v" "1" "-vf" "scale=1280:-2" out)
               ;; shorter than a second
               (org-presi--run 60 "ffmpeg" "-y" "-loglevel" "error" "-i" input
                               "-frames:v" "1" "-vf" "scale=1280:-2" out))
           (file-exists-p out) out))))

(defun org-presi--pdf-page (file page)
  "Page PAGE of PDF FILE as PNG (cached), or nil."
  (let* ((out (org-presi--cache-file (format "%s p%d" (org-presi--local-key file) page) "png"))
         (base (file-name-sans-extension out)))
    (if (file-exists-p out) out
      (and (org-presi--run 60 "pdftoppm" "-f" (number-to-string page) "-l" (number-to-string page)
                           "-r" "110" "-png" "-singlefile" file base)
           (file-exists-p out) out))))

(defun org-presi--web-shot (url)
  "Screenshot of web page URL, taking it now if needed (up to two minutes), or nil."
  (org-presi--web-media url)
  (let ((deadline (+ (float-time) 120)))
    (while (and (eq (gethash url org-presi--shot-status) 'loading) (< (float-time) deadline))
      (accept-process-output nil 0.2)))
  (let ((f (org-presi--shot-file url)))
    (and (file-exists-p f) f)))

(defun org-presi--file-of (src)
  "Local file of a media SRC from `org-presi--media' (\"/file/…\"), or nil."
  (when (string-prefix-p "/file/" src)
    (decode-coding-string
     (url-unhex-string (substring src 6 (string-search "#" src))) 'utf-8)))

(defun org-presi--org-link (target desc)
  "An Org link to TARGET (file or URL) described by DESC."
  (format "[[%s][%s]]"
          (if (or (string-match-p "\\`[a-z]+://" target) (string-prefix-p "file:" target))
              target
            (concat "file:" target))
          (replace-regexp-in-string "[][]" "" desc)))

(defun org-presi--export-media (media)
  "Org text showing MEDIA (from `org-presi--media'): a picture and a link, or nil."
  (let* ((kind (car media))
         (src (cdr media))
         (file (org-presi--file-of src))
         (page (if (string-match "#page=\\([0-9]+\\)" src) (string-to-number (match-string 1 src)) 1))
         pic link)
    (pcase kind
      ("video"
       (setq pic (org-presi--video-frame (or file src))
             link (org-presi--org-link (or file src)
                                       (concat "Video: " (file-name-nondirectory (or file src))))))
      ("youtube"
       (setq pic (org-presi--download (format "https://img.youtube.com/vi/%s/hqdefault.jpg" src))
             link (org-presi--org-link (concat "https://www.youtube.com/watch?v=" src) "Video on YouTube")))
      ("vimeo"
       (setq pic (org-presi--download (format "https://vumbnail.com/%s.jpg" src))
             link (org-presi--org-link (concat "https://vimeo.com/" src) "Video on Vimeo")))
      ("pdf"
       (let ((pdf (or file (org-presi--download (car (split-string src "#"))))))
         (setq pic (and pdf (org-presi--pdf-page pdf page))
               link (org-presi--org-link (or file (car (split-string src "#")))
                                         (format "%s, strana %d"
                                                 (file-name-nondirectory (or file (car (split-string src "#"))))
                                                 page)))))
      ("web"
       (setq pic (org-presi--web-shot src)
             link (org-presi--org-link src src))))
    (when pic
      (concat "#+ATTR_LATEX: :width 0.8\\linewidth\n"
              "#+ATTR_HTML: :width 80%\n"
              "[[file:" pic "]]\n\n" link "\n"))))

(defun org-presi--absolute-links (text dir)
  "TEXT with relative file links made absolute against DIR."
  (replace-regexp-in-string
   "\\[\\[\\(file:\\)?\\([^]:[*#(][^]]*?\\)\\(::[^]]*\\)?\\]"
   (lambda (m)
     (let ((scheme (match-string 1 m))
           (path (match-string 2 m))
           (search (or (match-string 3 m) "")))
       (if (and (not (file-name-absolute-p path))
                (not (string-prefix-p "~" path))
                (or scheme
                    (string-match-p "\\`\\.\\.?/" path)
                    (string-match-p "\\.[A-Za-z0-9]+\\'" path)))
           (concat "[[file:" (expand-file-name path dir) search "]")
         m)))
   text t t))

(defun org-presi--export-embed (target level chain)
  "Org text replacing an embed node's body: the TARGET content.
LEVEL is the embed heading's level, CHAIN the embeds it is inside of."
  (let* ((buf (plist-get target :buffer))
         (pos (plist-get target :pos)))
    (with-current-buffer buf
      (org-with-wide-buffer
       (let* ((dir (file-name-directory (or buffer-file-name default-directory)))
              body kids shift)
         (if pos
             (progn
               (goto-char pos)
               (let ((b (org-presi--body-bounds)))
                 (setq body (buffer-substring-no-properties (car b) (cdr b))
                       kids (buffer-substring-no-properties
                             (cdr b) (save-excursion (org-end-of-subtree t t) (point)))
                       shift (- level (org-outline-level)))))
           (goto-char (point-min))
           (unless (org-at-heading-p) (outline-next-heading))
           (setq body "" kids (buffer-substring-no-properties (point) (point-max)) shift level))
         ;; sub-headings at the right level under the embed heading
         (setq kids (with-temp-buffer
                      (insert kids)
                      (goto-char (point-min))
                      (while (re-search-forward "^\\(\\*+\\) " nil t)
                        (replace-match (make-string (max 1 (+ (length (match-string 1)) shift)) ?*)
                                       t t nil 1))
                      (buffer-string)))
         (let ((text (org-presi--absolute-links (concat (string-trim-right body) "\n" kids) dir)))
           (unless (string-suffix-p "\n" text) (setq text (concat text "\n")))
           ;; remembered on the text: nested embeds stop at cycles
           (propertize text 'org-presi-chain (cons (cons buf pos) chain))))))))

(defun org-presi--export-latex-images ()
  "Turn images LaTeX cannot include (SVG, WebP, GIF, AVIF, web) into local PNGs."
  (goto-char (point-min))
  (while (re-search-forward
          "\\[\\[\\(?:file:\\)?\\([^]]+?\\.\\(?:svg\\|webp\\|gif\\|avif\\|png\\|jpe?g\\)\\)\\]\\]" nil t)
    (let* ((path (match-string 1))
           (beg (match-beginning 0)) (end (match-end 0))
           (remote (string-match-p "\\`https?://" path))
           (file (if remote (org-presi--download path) (expand-file-name path)))
           (png (cond ((null file) nil)
                      ((string-match-p "\\.\\(?:svg\\|webp\\|gif\\|avif\\)\\'" (downcase path))
                       (org-presi--to-png file))
                      (remote file))))
      (when png
        (save-excursion
          (goto-char beg)
          (delete-region beg end)
          (insert "[[file:" png "]]"))))))

(defun org-presi--export-previews (backend)
  "Show in the exported document what a presentation shows.
See `org-presi-export-previews'.  BACKEND is the export backend's name.
Runs in the export's copy of the buffer, from
`org-export-before-parsing-functions'."
  (when (and org-presi-export-previews (not org-presi--rendering))
    (let ((latex (ignore-errors (org-export-derived-backend-p (org-export-get-backend backend) 'latex)))
          (count 0))
      (save-excursion
        (goto-char (point-min))
        (unless (org-at-heading-p) (outline-next-heading))
        (while (and (org-at-heading-p) (not (eobp)) (< (cl-incf count) 10000))
          (let* ((bounds (org-presi--body-bounds))
                 (body (string-trim (buffer-substring-no-properties (car bounds) (cdr bounds))))
                 (chain (get-text-property (point) 'org-presi-chain))
                 (elink (org-presi--embed-link body))
                 (target (and elink (org-presi--embed-resolve elink)))
                 (new (cond
                       ((consp target)
                        (unless (or (member (cons (plist-get target :buffer) (plist-get target :pos)) chain)
                                    (>= (length chain) org-presi-embed-max-depth))
                          (org-presi--export-embed target (org-outline-level) chain)))
                       ((null target)
                        (let ((media (org-presi--media body)))
                          (when (and media (not (equal (car media) "image")))
                            (org-presi--export-media media)))))))
            (when new
              (save-excursion
                (delete-region (car bounds) (cdr bounds))
                (goto-char (car bounds))
                (unless (bolp) (insert "\n"))
                (insert new))))
          (outline-next-heading))
        (when latex (org-presi--export-latex-images))))))

(add-hook 'org-export-before-parsing-functions #'org-presi--export-previews)

;;;; Static export

(defcustom org-presi-static-template
  (expand-file-name "../web/dist-static/index.html" org-presi--source-dir)
  "Single-file build of the web app used by `org-presi-export'."
  :type 'file)

(defun org-presi--export-copy (file media table)
  "Copy FILE into directory MEDIA once; return its path relative to the export.
TABLE maps source files to their exported names.  Nil when FILE is missing."
  (when (file-regular-p file)
    (or (gethash file table)
        (let ((name (concat (substring (md5 file) 0 8) "-" (file-name-nondirectory file))))
          (make-directory media t)
          (copy-file file (expand-file-name name media) t)
          (puthash file (concat "media/" name) table)))))

(defun org-presi--export-url (url media table base)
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
                      (org-presi--media-file-p path))
                 (expand-file-name (url-unhex-string path) base))))
         (new (and file (org-presi--export-copy file media table))))
    (if new (concat new frag) url)))

(defun org-presi--export-pdf-script (file media table)
  "Write FILE as a script holding its bytes in base64 (see web/src/pdf.ts).
Return its path relative to the export."
  (let* ((rel (concat (or (gethash file table)
                          (org-presi--export-copy file media table))
                      ".js"))
         (coding-system-for-write 'binary))
    (with-temp-file (expand-file-name rel (file-name-directory (directory-file-name media)))
      (set-buffer-multibyte nil)
      (insert-file-contents-literally file)
      (base64-encode-region (point-min) (point-max) t)
      (goto-char (point-min))
      (insert (format "window.__presiPdf=window.__presiPdf||{};window.__presiPdf[%S]=\"" rel))
      (goto-char (point-max))
      (insert "\";\n"))
    rel))

(defun org-presi--export-node (node media table base)
  "NODE (a plist from `org-presi--state') with its files exported."
  (let* ((fix-html
          (lambda (html)
            (if (not (stringp html)) html
              (replace-regexp-in-string
               "\\(src\\|href\\|poster\\)=\"\\([^\"]*\\)\""
               (lambda (m)
                 (format "%s=\"%s\"" (match-string 1 m)
                         (org-presi--export-url (match-string 2 m) media table base)))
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
              (setq m (plist-put m :data (org-presi--export-pdf-script file media table))))))
        (when (stringp src)
          (setq m (plist-put m :src (org-presi--export-url src media table base))))
        (when (stringp (plist-get m :thumb))
          (setq m (plist-put m :thumb (org-presi--export-url (plist-get m :thumb) media table base)))))
      (setq node (plist-put node :media m)))
    node))

;;;###autoload
(defun org-presi-export (dir)
  "Export the current Org buffer as a static presentation into DIR.
DIR gets index.html (the whole app and the presentation in one file;
opens from disk without Emacs or a server) and media/ with the images,
videos, PDFs and web page screenshots it uses."
  (interactive
   (list (read-directory-name
          "Export to: " nil nil nil
          (concat (file-name-base (or (buffer-file-name) (buffer-name))) "-presi/"))))
  (unless (derived-mode-p 'org-mode) (user-error "Not an Org buffer"))
  (unless (file-readable-p org-presi-static-template)
    (user-error "Missing %s (run npm run build in web/)" org-presi-static-template))
  (let* ((org-presi--buffer (current-buffer))
         (dir (file-name-as-directory (expand-file-name dir)))
         (media (expand-file-name "media/" dir))
         (base (file-name-directory (or (buffer-file-name) default-directory)))
         (table (make-hash-table :test 'equal))
         (state (org-presi--state))
         (deadline (+ (float-time) 180)))
    ;; Wait for web page screenshots still being taken.
    (when (or org-presi--shot-queue (process-live-p org-presi--shot-process))
      (message "org-presi: waiting for web page previews…")
      (while (and (or org-presi--shot-queue (process-live-p org-presi--shot-process))
                  (< (float-time) deadline))
        (accept-process-output nil 0.2))
      (setq state (org-presi--state)))
    (make-directory dir t)
    (when (file-directory-p media) (delete-directory media t))
    (setq state (plist-put state :nodes
                           (vconcat (mapcar (lambda (n) (org-presi--export-node n media table base))
                                            (plist-get state :nodes)))))
    (setq state (plist-put state :acks (make-hash-table :test 'equal)))
    (let* ((json (json-serialize state))
           (json (if (multibyte-string-p json) json (decode-coding-string json 'utf-8)))
           ;; "</script>" inside the data must not end the script element.
           (json (replace-regexp-in-string "</" "<\\/" json t t))
           (index (expand-file-name "index.html" dir))
           (coding-system-for-write 'utf-8-unix))
      (with-temp-file index
        (insert-file-contents org-presi-static-template)
        (goto-char (point-min))
        (when (re-search-forward "<title>[^<]*</title>" nil t)
          (replace-match (concat "<title>" (org-html-encode-plain-text (plist-get state :title))
                                 "</title>")
                         t t))
        (goto-char (point-min))
        (unless (search-forward "<head>" nil t) (error "Invalid template"))
        (insert "\n<script>window.PRESI_STATE=" json ";</script>"))
      (message "org-presi: exported to %s (%d files in media/)"
               index (hash-table-count table))
      index)))

(provide 'org-presi)
;;; org-presi.el ends here
