;;; org-upwell-core.el --- Identity of the stuff work is done with  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 yoshzucker

;; Author: yoshzucker
;; URL: https://github.com/yoshzucker/org-upwell

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; The dependency root.  Everything else requires this file and this file
;; requires nothing of ours.
;;
;; A thing is not a path.  Paths, URLs and Office protocols are
;; appearances of one identity.  Claims point *up* at a user heading's org-id
;; -- a project, a task, a meeting -- never the other way around.  The heading
;; does not list files; the list is a query.
;;
;; The store is where those records live.  It is an Org file today because
;; that made it readable by hand while the shape was still moving -- nothing
;; here depends on it, and a record would be a record as a row in a database.
;; What it holds is not work: no TODO keyword, and out of `org-agenda-files',
;; for the same reason org-convect keeps goals out of the daily agenda.
;;
;; Three words, kept apart on purpose.  A *heading* is always one of the
;; reader's own -- a project, a task, a meeting, in their own files, never
;; something in the store.  A *thing* is a file, a directory or a URL.  A
;; *record* is what the store keeps about one thing: its name, how it came to
;; be seen, and which headings hold it.  In code a record is an item plist,
;; and ITEM is what the argument is called.

;;; Code:

(require 'org)
(require 'org-id)
(require 'seq)
(require 'cl-lib)
(require 'subr-x)

(defgroup org-upwell nil
  "Files and URLs rising to the heading that is being lived."
  :group 'org
  :prefix "org-upwell-")

(defcustom org-upwell-file-name "upwell.org"
  "Basename of the store, under `org-upwell-directory'."
  :type 'string
  :group 'org-upwell)

(defcustom org-upwell-directory nil
  "Directory of the store, or nil to use `org-directory'.

The demo redirects this rather than `org-directory', so invented files
never land among the real ones."
  :type '(choice (const :tag "org-directory" nil) directory)
  :group 'org-upwell)

(defcustom org-upwell-trace-directory nil
  "Directory of the watcher's daily JSONL files.

Nil means `~/.local/share/org-upwell/'.  The watcher and Emacs must agree,
which is why the default is a path that does not depend on `org-directory'
-- the watcher runs without Emacs."
  :type '(choice (const :tag "XDG data home" nil) directory)
  :group 'org-upwell)

(defcustom org-upwell-open-function nil
  "Function of one path used to open a local file, or nil.

Nil uses `org-open-file'.  Dotfiles that already have an open policy
\(office files to the OS, and so on) should set this to that function.

A *file*, and only a file.  A directory is opened in dired, which is what
opening a directory means in Emacs and is not a question about which
extensions belong to which application.  The way out to the file manager
is `org-upwell-open-directory', on its own key."
  :type '(choice (const :tag "org-open-file" nil) function)
  :group 'org-upwell)

(defconst org-upwell-prop-flag "UPWELL"
  "Property whose presence tells a record from anything else in the store.")

(defconst org-upwell-prop-path "UPWELL_PATH")
(defconst org-upwell-prop-url "UPWELL_URL")
(defconst org-upwell-prop-office "UPWELL_OFFICE")
(defconst org-upwell-prop-file-id "UPWELL_FILE_ID")
(defconst org-upwell-prop-claims "UPWELL_CLAIMS")
(defconst org-upwell-prop-provenance "UPWELL_PROVENANCE")
(defconst org-upwell-prop-captured "UPWELL_CAPTURED")
(defconst org-upwell-prop-opened "UPWELL_OPENED")
(defconst org-upwell-prop-stale "UPWELL_STALE")
(defconst org-upwell-prop-forgotten "UPWELL_FORGOTTEN"
  "Property saying a record was forgotten, and when.

A forgotten record is kept rather than deleted, which is the only way
forgetting can hold: the trace log still has the sighting that minted it,
and the intersection runs every minute, so a record deleted at three
o\='clock is minted again at four minutes past.  What is left behind is a
no, written down for the same reason a rejection is.")
(defconst org-upwell-prop-kind "UPWELL_KIND"
  "Property saying whether the thing is a file or a directory.

Always the string \"file\" or \"dir\".  A property value has to be a string
-- `org-entry-put\=' refuses anything else -- and a field that goes in as a
symbol and comes back as a string never compares equal to itself, which
makes every save think the heading changed.")

(defvar org-upwell-last-bench-id nil
  "Org-id of the heading last expanded.

Used when a new heading is clocked in: whatever is already claimed to
this id is provisionally claimed to the new one, so a DONE job's files
follow the next action without being pinned again.")

;;;; Paths

(defun org-upwell-file ()
  "Absolute path of the store.

Resolved on each call rather than at load: `org-directory' is often set
after this library is loaded."
  (expand-file-name org-upwell-file-name
                    (or org-upwell-directory
                        (bound-and-true-p org-directory)
                        "~/")))

(defun org-upwell-trace-directory ()
  "Absolute directory of the daily trace logs."
  (file-name-as-directory
   (expand-file-name
    (or org-upwell-trace-directory
        (expand-file-name "org-upwell"
                          (or (getenv "XDG_DATA_HOME")
                              (expand-file-name ".local/share"
                                                (expand-file-name "~"))))))))

(defun org-upwell-trace-file (&optional time)
  "JSONL path for the local day of TIME (now when omitted)."
  (expand-file-name
   (format "trace-%s.jsonl" (format-time-string "%Y-%m-%d" time))
   (org-upwell-trace-directory)))

(defun org-upwell--script (name)
  "Path of bundled helper NAME.

Looked for under `script/' beside this library, then beside it: a package
manager may flatten the directory, and the watcher should still find its
half of the contract."
  (let* ((dir (file-name-directory (or (locate-library "org-upwell")
                                       (locate-library "org-upwell-core")
                                       default-directory)))
         (candidates (list (expand-file-name (concat "script/" name) dir)
                           (expand-file-name name dir))))
    (or (seq-find #'file-exists-p candidates)
        (car candidates))))

;;;; File-id

(defun org-upwell-file-id (path)
  "Return a durable id for PATH, or nil if it cannot be read.

Emacs's inode and device numbers survive a rename on the same volume.
They are the portable half of the Windows file index / macOS ino pair;
the watcher may also send its own id, which is stored as given."
  (when (and path (file-exists-p path))
    (let* ((attrs (file-attributes path 'integer))
           (ino (and attrs (file-attribute-inode-number attrs)))
           (dev (and attrs (file-attribute-device-number attrs))))
      (when (and ino dev)
        (format "%s:%s" dev ino)))))

(defun org-upwell-file-id-equal (a b)
  "Return non-nil when file-ids A and B name the same object."
  (and a b (string= a b)))

;;;; Office protocol

(defconst org-upwell-office-markers
  '(("/:x:/" . "excel") ("/:p:/" . "powerpoint") ("/:w:/" . "word"))
  "SharePoint short-link markers, and the application each one means.

All they say is which application opens it.  The file may be an xlsx or
an xls and the link does not tell you which, which is why the form column
falls back to a word for the kind of thing rather than inventing an
extension it has not seen.")

(defconst org-upwell-office-extensions
  '(("xlsx" . "excel") ("xlsm" . "excel") ("xls" . "excel")
    ("pptx" . "powerpoint") ("pptm" . "powerpoint") ("ppt" . "powerpoint")
    ("docx" . "word") ("docm" . "word") ("doc" . "word"))
  "Extensions that open in an Office application.

Read twice: to mint the protocol that opens a URL in the application, and
to say what a thing is on the bench.  One table, because two would
disagree the first time one of them was added to.")

(defconst org-upwell-page-extensions
  '("aspx" "asp" "html" "htm" "php" "jsp" "cgi" "do")
  "Extensions that are a page rather than a document.

A SharePoint site page is an .aspx, and putting \"aspx\" in the form
column would answer the question with a fact nobody asked about -- what
it is, is a page.")

(defun org-upwell-url-extension (url)
  "Return the file extension URL names, lowercased, or nil.

Two places carry it: the last part of the path, and SharePoint\='s
`file=\=' parameter, which is where the name lives when the path is a
`Doc.aspx\=' with an id in it.  Anything longer than five characters is
not an extension, whatever it is sitting after a dot."
  (when (and url (stringp url))
    (let* ((named (and (string-match "[?&]file=\\([^&#]+\\)" url)
                       (match-string 1 url)))
           (bare (replace-regexp-in-string "[?#].*\\'" "" url))
           (last (file-name-nondirectory (directory-file-name bare)))
           (ext (or (and named (file-name-extension named))
                    (file-name-extension last))))
      (org-upwell--extension-p ext))))

(defun org-upwell-office-app (url)
  "Return \"excel\", \"powerpoint\" or \"word\" for URL, or nil."
  (when (and url (stringp url))
    (or (cdr (seq-find (lambda (m) (string-match-p (regexp-quote (car m)) url))
                       org-upwell-office-markers))
        (cdr (assoc (org-upwell-url-extension url)
                    org-upwell-office-extensions))
        (cond
         ((string-match-p "onedrive\\.live\\.com.*excel" url) "excel")
         ((string-match-p "office\\.com/launch/excel" url) "excel")
         ((string-match-p "office\\.com/launch/powerpoint" url) "powerpoint")
         ((string-match-p "office\\.com/launch/word" url) "word")))))

(defun org-upwell-mint-office (url)
  "Return an `ms-*:ofe|u|' protocol for URL, or nil if it is not Office.

SharePoint and OneDrive links are the reason this exists: a browser URL
does not open in Excel, and the hand-built prefix is the whole ritual
this package is here to stop repeating."
  (when (and url (stringp url) (not (string-empty-p url)))
    (let ((url (string-trim url)))
      (cond
       ((string-match-p "\\`ms-\\(excel\\|powerpoint\\|word\\):" url) url)
       ((not (string-match-p "\\`https?://" url)) nil)
       (t
        (when-let ((app (org-upwell-office-app url)))
          (concat "ms-" app ":ofe|u|" url)))))))

(defconst org-upwell-office-forms
  '(("excel" . "sheet") ("powerpoint" . "slides") ("word" . "doc"))
  "What to call a thing when all that is known is which application opens it.

A word for the kind of thing, rather than a guessed extension: a
`/:p:/\=' link may be a pptx or a ppt and says neither, and a column that
answered \"pptx\" would be stating something it had not seen.")

(defconst org-upwell-form-width 6
  "Columns the form column is written to.

Named because two things depend on it agreeing: the width the row is drawn
at, and what `org-upwell-form\' will call an extension at all.")

(defun org-upwell--extension-p (ext)
  "Return EXT downcased when it could be an extension at all, else nil.

Short enough for the column it is printed in, and made of the characters
extensions are made of.  A name is not obliged to keep its dots for filing:
a folder called \"会議資料.説明用\" has an extension of \"説明用\" by the only
rule `file-name-extension\' has, and a URL can end in anything.  Printing
either where the kind of thing goes answers a question nobody asked with a
word that is not a kind.

One rule, because it was two: the URL side had it and the path side did
not, so the same dot was read differently depending on which it sat in."
  (and ext
       (string-match-p (format "\\`[A-Za-z0-9]\\{1,%d\\}\\'"
                               org-upwell-form-width)
                       ext)
       (downcase ext)))

(defun org-upwell-form (item)
  "Return a short word for what ITEM is: an extension, or a kind.

The third of the three things that make a row worth trusting -- the name
says what it is called, the where says where it lives, and this says what
kind of thing it is.  Between them a row identifies something well enough
to open it, or to decide not to.

The extension when it is known, because that is the most anybody can say
in six columns -- and when it will not fit in them it is not an extension.
`file-name-extension\' answers with whatever follows the last dot, so a
folder called \"acme v1.2 handover\" has an extension of \"2 handover\".
Reading that as the kind of thing a row is says nothing and costs the row
its shape.  A word for the kind only when the extension is not
there to be read: a SharePoint short link says which application opens it
and nothing else.  A page is a page whatever it is called -- an .aspx in
this column would answer a question nobody asked."
  (let ((path (plist-get item :path))
        (url (or (plist-get item :url) (plist-get item :office))))
    (cond
     ((org-upwell-directory-item-p item) "dir")
     (path (or (org-upwell--extension-p (file-name-extension path)) "file"))
     (url
      (let ((ext (org-upwell-url-extension url)))
        (cond
         ((and ext (not (member ext org-upwell-page-extensions))) ext)
         ((cdr (assoc (org-upwell-office-app url) org-upwell-office-forms)))
         (t "page"))))
     (t ""))))

(defcustom org-upwell-search-roots '("~/Downloads/")
  "The trees this person's work files live in.

Asked two questions, and they are the same question.  When a stored path
has gone, a file that was renamed or filed away into a `done\=' directory is
found again by its file-id or its basename under these.  And when Emacs
itself is the window in front, a file under these is work and worth
writing down, while one outside them is a configuration file, a library,
or this package\='s own store -- see `org-upwell-sight-mode\='.

Only directories that exist are used, so one list may name the trees of
several machines.

Keep it short.  The first use walks it on every appearance that has gone
stale, and a root the size of a whole home directory turns a resolve into
a wait."
  :type '(repeat directory)
  :group 'org-upwell)

(defun org-upwell--search-roots ()
  "Existing directories among `org-upwell-search-roots'."
  (seq-filter #'file-directory-p
              (delq nil (mapcar (lambda (d) (and d (expand-file-name d)))
                                org-upwell-search-roots))))

(defvar org-upwell-listing-modes '(org-upwell-bench-mode)
  "Modes whose buffers are listings somebody is choosing from.

A listing is a strip of things to pick between, so whatever gets picked
has to open somewhere else: putting it in the listing's own window
deletes the very thing the next pick would be made from.  The window
rules read this list rather than naming one mode, because there is more
than one listing now and the rule was never about which.

Each listing adds its own mode here.")

(defun org-upwell--command-key (command)
  "The key COMMAND is on in this buffer, or nil when it is on none.

`substitute-command-keys\=' answers with \\[execute-extended-command] and
the name where nothing is bound, which is how an unbound one is known."
  (let ((keys (substitute-command-keys (format "\\[%s]" command))))
    (unless (string-prefix-p "M-x " keys) keys)))

(defun org-upwell--legend (commands width headings &optional tail)
  "The foot of a listing: what can be done from here, and which key does it.

COMMANDS is a list of (COMMAND SCOPE WHAT).  HEADINGS is an alist of
(SCOPE LONG SHORT) giving the line above each group, long or short by
whether the long one fits -- and cut to the width where neither does,
because a promise to fit has to hold at every width.  TAIL is candidate
closing lines, longest first; the longest that fits is used.

WIDTH is the columns available.  Two pairs of key and text sit side by
side when they fit, one column when they do not -- these buffers truncate
rather than wrap, so a line too long for the window is not a line that
wraps, it is a line whose end nobody ever sees.

The keys come from the keymap rather than from a table here, because a
configuration is expected to move them and a printed key would then be a
printed lie at the foot of every listing."
  (let* ((rows (mapcar (pcase-lambda (`(,command ,scope ,what))
                         (list scope
                               (or (org-upwell--command-key command) "")
                               what))
                       commands))
         (keyw (apply #'max 1 (mapcar (lambda (r) (string-width (nth 1 r))) rows)))
         ;; Never wider than one column of this window.  A label is a phrase
         ;; rather than two words now, and a foot that promises to fit has to
         ;; keep the promise on the narrowest bench somebody drags out.
         (whatw (min (apply #'max 1 (mapcar (lambda (r) (string-width (nth 2 r)))
                                            rows))
                     (max 6 (- width 4 keyw 2))))
         (cell (+ 4 keyw 2 whatw))
         (pairs (if (>= width (+ (* 2 cell) 2)) 2 1))
         (out ""))
    (pcase-dolist (`(,scope ,heading ,short) headings)
      (let ((group (seq-filter (lambda (r) (eq (nth 0 r) scope)) rows)))
        (when group
          (setq out (concat out
                            (propertize
                             (format "%s\n"
                                     (truncate-string-to-width
                                      (if (<= (string-width heading) width)
                                          heading short)
                                      width 0 nil t))
                             'face 'shadow)))
          ;; Down the first column and then down the second, so the eye
          ;; reads a column rather than hopping across a row.
          (let* ((n (length group))
                 (per (if (= pairs 2) (/ (+ n 1) 2) n)))
            (dotimes (i per)
              (let ((line ""))
                (dotimes (c pairs)
                  (when-let ((r (nth (+ i (* c per)) group)))
                    (setq line
                          (concat line
                                  (format (format "    %%-%ds  " keyw) (nth 1 r))
                                  (propertize
                                   (truncate-string-to-width
                                    (nth 2 r) whatw 0 ?\s t)
                                   'face 'shadow)))))
                (setq out (concat out (string-trim-right line) "\n"))))))))
    (if (null tail)
        out
      (concat out
              (propertize
               (concat (seq-find (lambda (line) (<= (string-width line) width))
                                 tail "")
                       "\n")
               'face 'shadow)))))

(defun org-upwell-working-directory (domain)
  "Where DOMAIN\='s work is done: (DIRECTORY . marked) or (DIRECTORY . guessed).

Nil when there is nothing to say.

Marked wins.  `:UPWELL_DIR:\=' on the heading is the answer somebody gave,
it is inherited, so writing it once on a project answers for every task
under it -- and it is the same property `org-upwell-create\=' already puts
new files in, because those are one fact and not two.

Guessed otherwise, from where this heading\='s files already are: the
directory holding the most of them.  Free, and right often enough to
offer -- but it is a count, and a heading whose downloads have piled up
answers with the download directory.  So which way the answer came is
part of the answer, and whatever asks has to be able to say so."
  (let ((marked (plist-get domain :dir)))
    (cond
     ((and marked (not (string-empty-p marked)))
      (cons (directory-file-name (expand-file-name marked)) 'marked))
     (t
      (let ((counts (make-hash-table :test 'equal))
            best best-n)
        (dolist (m (plist-get domain :items))
          (let ((path (plist-get m :path)))
            (when (and path (not (org-upwell-directory-item-p m)))
              (let ((dir (directory-file-name
                          (file-name-directory
                           (directory-file-name path)))))
                (puthash dir (1+ (gethash dir counts 0)) counts)))))
        (maphash (lambda (dir n)
                   (when (or (null best-n) (> n best-n))
                     (setq best dir best-n n)))
                 counts)
        (and best (cons best 'guessed)))))))

(defun org-upwell-kind (item)
  "Return \"dir\" or \"file\" for ITEM.

\"file\" when the store does not say.  A record written before the field
existed carries nothing, and a directory among those reads as a file until
the next time it is sighted -- which is the moment the field is filled in."
  (or (plist-get item :kind) "file"))

(defun org-upwell-directory-item-p (item)
  "Return non-nil when ITEM is a directory rather than a file."
  (equal "dir" (org-upwell-kind item)))

(defun org-upwell--looks-like-url (s)
  "Return non-nil when S is an http(s) URL."
  (and s (string-match-p "\\`https?://" s)))

;;;; Claims

(defconst org-upwell-claim-statuses '(provisional confirmed rejected)
  "Statuses a claim may carry.

`provisional' is what a machine wrote -- the watcher, or the clock
intersection.  `confirmed' and `rejected' are what a person said, and
neither is undone by a later intersection.")

(defun org-upwell--parse-claims (s)
  "Parse UPWELL_CLAIMS string S into a list of (:id ID :status STATUS).
STATUS is one of `org-upwell-claim-statuses'."
  (let (out)
    (dolist (part (and s (split-string s "," t "[ \t\n]+")) out)
      (let* ((bits (split-string part "|" t))
             (word (and (cadr bits) (string-remove-prefix ":" (cadr bits))))
             (status (car (member (and word (intern-soft word))
                                  org-upwell-claim-statuses))))
        (when (car bits)
          (push (list :id (car bits)
                      :status (or status 'provisional))
                out))))
    (nreverse out)))

(defun org-upwell--format-claims (claims)
  "Serialize CLAIMS back into a property value."
  (mapconcat
   (lambda (c)
     (format "%s|%s"
             (plist-get c :id)
             (or (car (member (plist-get c :status) org-upwell-claim-statuses))
                 'provisional)))
   claims
   ","))

(defun org-upwell-claim-status (claims heading-id)
  "Return the status of HEADING-ID in CLAIMS, or nil."
  (let ((hit (seq-find (lambda (c) (equal (plist-get c :id) heading-id))
                       claims)))
    (and hit (plist-get hit :status))))

(defun org-upwell-claims-put (claims heading-id status)
  "Return CLAIMS with HEADING-ID set to STATUS.

An answer a person gave is never overwritten by a machine: the watcher
and the clock intersection write `provisional', and neither `confirmed'
nor `rejected' gives way to it.  A person may still change their mind --
a pin or the review writes those two directly."
  (let ((found nil)
        out)
    (dolist (c claims)
      (if (equal (plist-get c :id) heading-id)
          (progn
            (setq found t)
            (push (list :id heading-id
                        :status (if (and (eq status 'provisional)
                                         (memq (plist-get c :status)
                                               '(confirmed rejected)))
                                    (plist-get c :status)
                                  status))
                  out))
        (push c out)))
    (unless found
      (push (list :id heading-id :status status) out))
    (nreverse out)))

(defun org-upwell-claims-remove (claims heading-id)
  "Return CLAIMS without HEADING-ID."
  (seq-remove (lambda (c) (equal (plist-get c :id) heading-id)) claims))

(defun org-upwell-claim-live-p (claim)
  "Return non-nil when CLAIM attaches its thing to a heading.

A rejection is recorded as a claim so a later intersection does not
propose it again, but it does not put the file on the heading."
  (memq (plist-get claim :status) '(provisional confirmed)))

(defun org-upwell-unclaimed-p (item)
  "Return non-nil when no heading holds ITEM.

An item every heading has rejected is unclaimed again: the file is
still a signal, it just has nowhere to rise to."
  (null (seq-filter #'org-upwell-claim-live-p (plist-get item :claims))))

;;;; Store

(defun org-upwell--ensure-file ()
  "Create the store if it does not exist.  Return its path."
  (let ((f (org-upwell-file)))
    (unless (file-exists-p f)
      (make-directory (file-name-directory f) t)
      (with-temp-file f
        (insert "#+title: upwell\n"
                "#+startup: overview\n\n"
                "# Records of what was seen.  Not work.  Not in the agenda.\n")))
    f))

(defun org-upwell-basename (path)
  "Return the last component of PATH, whether it names a file or a directory.

`file-name-nondirectory' answers nothing at all for a path that ends in a
separator, and that is the shape a directory arrives in: a watcher reporting
the window somebody had open, rather than a file they had selected.  An
item with no name is a blank line on the bench."
  (and path
       (let ((base (file-name-nondirectory (directory-file-name path))))
         (and (not (string-empty-p base)) base))))

(defun org-upwell--heading-plist ()
  "Read the record at point into an item plist.  Point must be on it."
  (let* ((id (org-entry-get (point) "ID"))
         (title (org-get-heading t t t t))
         (path (org-entry-get (point) org-upwell-prop-path))
         (url (org-entry-get (point) org-upwell-prop-url))
         (office (org-entry-get (point) org-upwell-prop-office))
         (file-id (org-entry-get (point) org-upwell-prop-file-id))
         (claims (org-upwell--parse-claims
                  (org-entry-get (point) org-upwell-prop-claims))))
    (list :id id
          :name title
          :path path
          :url url
          :office office
          :file-id file-id
          :claims claims
          :provenance (org-entry-get (point) org-upwell-prop-provenance)
          :captured (org-entry-get (point) org-upwell-prop-captured)
          :opened (org-entry-get (point) org-upwell-prop-opened)
          ;; `t\=' rather than the stored "t": what goes in has to be what
          ;; comes out, or `org-upwell--unchanged-p\=' calls every stale record
          ;; changed and sends the store to disk on every resolve.
          :stale (and (org-entry-get (point) org-upwell-prop-stale) t)
          :kind (org-entry-get (point) org-upwell-prop-kind)
          :forgotten (org-entry-get (point) org-upwell-prop-forgotten)
          :marker (point-marker))))

(defvar org-upwell--store nil
  "Records read once, while `org-upwell-with-store' holds the store open.

Nil outside that form, and every read walks the file again -- which is right
for a command, where the file may have been edited since the last one.")

(defvar org-upwell--store-held nil
  "Non-nil while `org-upwell-with-store' is holding the store open.")

(defvar org-upwell--store-walks 0
  "How many times the file has actually been walked.  Read by the tests.")

(defmacro org-upwell-with-store (&rest body)
  "Run BODY with the store read once and written once.

Reading is the expensive half.  `org-upwell-save' asks
`org-upwell-find-any' whether a thing is already stored, and that asks
`org-upwell-find' up to five times, and each of those used to walk the whole
file.  One trace therefore walked a hundred-record store several times over,
and a background pass over a day of traces walked it hundreds of times --
seconds of work, and enough consing to send the garbage collector round
several times in the middle of somebody's typing.

Writing is the other half.  Saving after every record wrote the file once per
trace.  Here the writing waits until the end and happens once, if anything
changed at all."
  (declare (indent 0) (debug t))
  `(if org-upwell--store-held
       (progn ,@body)                   ; already held; do not save twice
     (let ((org-upwell--store nil)
           (org-upwell--store-held t))
       (unwind-protect (progn ,@body)
         (org-upwell--save-store)))))

(defun org-upwell--save-store ()
  "Write the store if anything changed.  Quiet: this runs from a timer."
  (let ((buf (get-file-buffer (org-upwell-file))))
    (when (and buf (buffer-modified-p buf))
      (with-current-buffer buf
        (let ((save-silently t))
          (save-buffer))))))

(defun org-upwell-items ()
  "Return every record the store holds, each as an item plist.

The store is small -- live work, not an archive -- so this is a walk, not an
index.  Inside `org-upwell-with-store' the walk happens once and the rest of
the reads come back from what it found."
  (or org-upwell--store
      (let ((f (org-upwell-file))
            items)
        (when (file-exists-p f)
          (cl-incf org-upwell--store-walks)
          (with-current-buffer (find-file-noselect f)
            (org-with-wide-buffer
             (org-map-entries
              (lambda ()
                (when (org-entry-get (point) org-upwell-prop-flag)
                  (push (org-upwell--heading-plist) items)))
              nil 'file))))
        (setq items (nreverse items))
        (when org-upwell--store-held
          (setq org-upwell--store items))
        items)))

(defun org-upwell--store-remember (item)
  "Put ITEM into the held store, replacing the record with the same id.

Dropping the whole thing instead would make the next read walk the file
again, which is one walk per write -- the cost this exists to remove."
  (when org-upwell--store-held
    (let ((id (plist-get item :id)))
      (setq org-upwell--store
            (append (seq-remove (lambda (m) (equal (plist-get m :id) id))
                                org-upwell--store)
                    (list item))))))

(defun org-upwell-find (key value)
  "Return the first record whose KEY equals VALUE.

KEY is `:id', `:path', `:url', `:office' or `:file-id'."
  (seq-find (lambda (m)
              (let ((v (plist-get m key)))
                (and v value (string= v value))))
            (org-upwell-items)))

(defun org-upwell-find-any (spec)
  "Return an existing record matching SPEC, a plist of appearances.

Match order: id, file-id, path, url, office.  The first hit wins, so a
renamed file that kept its file-id is found before a new path is created."
  (or (and (plist-get spec :id)
           (org-upwell-find :id (plist-get spec :id)))
      (and (plist-get spec :file-id)
           (org-upwell-find :file-id (plist-get spec :file-id)))
      (and (plist-get spec :path)
           (org-upwell-find :path (plist-get spec :path)))
      (and (plist-get spec :url)
           (org-upwell-find :url (plist-get spec :url)))
      (and (plist-get spec :office)
           (org-upwell-find :office (plist-get spec :office)))))

(defun org-upwell--unchanged-p (item existing)
  "Return non-nil when writing ITEM would leave the store exactly as it is.

The background pass sees the same traces again every time it runs, and
rewriting a heading with the values it already holds costs a property edit
apiece and marks the file dirty, so the store is written out once a minute
for nothing."
  (and existing
       (equal (org-upwell--format-claims (plist-get item :claims))
              (org-upwell--format-claims (plist-get existing :claims)))
       (seq-every-p (lambda (key)
                      (equal (plist-get item key) (plist-get existing key)))
                    '(:id :name :path :url :office :file-id
                      :provenance :captured :opened :stale :kind
                      :forgotten))))

(defun org-upwell--write-at-point (item)
  "Write ITEM's fields onto the record at point."
  (org-entry-put (point) org-upwell-prop-flag "t")
  (when (plist-get item :id)
    (org-entry-put (point) "ID" (plist-get item :id)))
  (dolist (pair `((,org-upwell-prop-path :path)
                  (,org-upwell-prop-url :url)
                  (,org-upwell-prop-office :office)
                  (,org-upwell-prop-file-id :file-id)
                  (,org-upwell-prop-provenance :provenance)
                  (,org-upwell-prop-captured :captured)
                  (,org-upwell-prop-opened :opened)
                  (,org-upwell-prop-kind :kind)
                  (,org-upwell-prop-forgotten :forgotten)))
    (let ((val (plist-get item (cadr pair))))
      (if (and val (not (string-empty-p val)))
          (org-entry-put (point) (car pair) val)
        (org-entry-delete (point) (car pair)))))
  (if (plist-get item :stale)
      (org-entry-put (point) org-upwell-prop-stale "t")
    (org-entry-delete (point) org-upwell-prop-stale))
  (let ((claims (plist-get item :claims)))
    (if claims
        (org-entry-put (point) org-upwell-prop-claims
                       (org-upwell--format-claims claims))
      (org-entry-delete (point) org-upwell-prop-claims))))

(defun org-upwell-save (item)
  "Insert or update ITEM in the store.  Return the saved plist.

Identity is the `:id'.  An item without one is given a UUID.  Appearances
already stored are filled in, never cleared, by a save that omits them --
a trace that knows the path must not wipe a protocol the pin already had.
`:claims' and `:stale' are the exceptions: a caller that names them owns
them, so the last claim can actually be taken off."
  (org-upwell--ensure-file)
  ;; A directory arrives with a separator on the end from one watcher and
  ;; without it from another, and identity is exact string equality -- so one
  ;; directory became two records depending on who saw it.  Trimmed before
  ;; anything is asked about it, and without touching the disk: a file path
  ;; never ends in a separator, so this only ever changes a directory.
  (when (plist-get item :path)
    (setq item (plist-put (copy-sequence item) :path
                          (directory-file-name (plist-get item :path)))))
  (let* ((existing (or (and (plist-get item :id)
                            (org-upwell-find :id (plist-get item :id)))
                       (org-upwell-find-any item)))
         (id (or (plist-get item :id)
                 (and existing (plist-get existing :id))
                 (org-id-uuid)))
         (merged
          (list :id id
                ;; `:name\=' is a decision and `:seen-as\=' a sighting, so a
                ;; name already stored outranks whatever a window was
                ;; called this minute.  Without that, tidying a name lasted
                ;; until the next pass of the intersection put the
                ;; browser\='s own words back.
                :name (or (plist-get item :name)
                          (and existing (plist-get existing :name))
                          (plist-get item :seen-as)
                          (org-upwell-basename (plist-get item :path))
                          (or (plist-get item :url) "file"))
                :path (or (plist-get item :path)
                          (and existing (plist-get existing :path)))
                :url (or (plist-get item :url)
                         (and existing (plist-get existing :url)))
                :office (or (plist-get item :office)
                            (and existing (plist-get existing :office)))
                :file-id (or (plist-get item :file-id)
                             (and existing (plist-get existing :file-id)))
                :claims (if (plist-member item :claims)
                            (plist-get item :claims)
                          (and existing (plist-get existing :claims)))
                ;; The first answer, like `:captured\='.  A file somebody
                ;; pinned does not become a trace because the watcher
                ;; noticed it afterwards.
                :provenance (or (and existing (plist-get existing :provenance))
                                (plist-get item :provenance))
                :captured (or (and existing (plist-get existing :captured))
                              (plist-get item :captured)
                              (format-time-string "%Y-%m-%dT%H:%M:%S%z"))
                :opened (or (plist-get item :opened)
                            (and existing (plist-get existing :opened)))
                :stale (if (plist-member item :stale)
                           (and (plist-get item :stale) t)
                         (and existing (plist-get existing :stale) t))
                :kind (or (plist-get item :kind)
                          (and existing (plist-get existing :kind)))
                :forgotten (if (plist-member item :forgotten)
                               (plist-get item :forgotten)
                             (and existing (plist-get existing :forgotten)))
                :marker (and existing (plist-get existing :marker)))))
    (when (and (plist-get merged :url) (not (plist-get merged :office)))
      (let ((minted (org-upwell-mint-office (plist-get merged :url))))
        (when minted (setq merged (plist-put merged :office minted)))))
    (when (and (plist-get merged :path)
               (not (plist-get merged :file-id))
               (file-exists-p (plist-get merged :path)))
      (setq merged (plist-put merged :file-id
                              (org-upwell-file-id (plist-get merged :path)))))
    ;; Asked here and not when reading: reading happens on every walk of the
    ;; store, and one of these paths may be on a file server where a stat is
    ;; not free.  Here the disk has already answered for the file-id.
    (when (and (plist-get merged :path) (not (plist-get merged :kind)))
      (setq merged (plist-put merged :kind
                              (if (file-directory-p (plist-get merged :path))
                                  "dir" "file"))))
    (when (org-upwell--unchanged-p merged existing)
      (org-upwell--store-remember merged)
      (setq merged nil))
    (when merged
     (with-current-buffer (find-file-noselect (org-upwell-file))
      (org-with-wide-buffer
       (if (and (plist-get merged :marker)
                (eq (marker-buffer (plist-get merged :marker))
                    (current-buffer)))
           (goto-char (plist-get merged :marker))
         (goto-char (point-max))
         (unless (bolp) (insert "\n"))
         (insert "* " (plist-get merged :name) "\n")
         (forward-line -1))
       (org-upwell--write-at-point merged)
       (let ((name (plist-get merged :name)))
         (unless (equal (org-get-heading t t t t) name)
           (org-edit-headline name)))
       (setq merged (plist-put merged :marker (point-marker)))
       (unless org-upwell--store-held
         (save-buffer)))))
    (if merged
        (progn (org-upwell--store-remember merged) merged)
      existing)))

(defun org-upwell-claim (item heading-id status)
  "Claim ITEM to HEADING-ID at STATUS.  Return the saved item.

Confirmed is sticky: a later provisional write for the same heading does
not undo a person having said this belongs there.

The claims written are the ones on ITEM, so claiming the same thing to a
second heading has to be handed what the first call returned.  Passing
the plist again drops the claim in between, silently -- everything here
re-reads before claiming, which is why nothing has been bitten by it."
  (let* ((m (if (plist-get item :id) item (org-upwell-save item)))
         (claims (org-upwell-claims-put (plist-get m :claims)
                                        heading-id status))
         (merged (plist-put (copy-sequence m) :claims claims)))
    ;; A person\='s yes undoes their earlier no.  The clock\='s guess does not:
    ;; the thing that got forgotten is usually the thing the watcher keeps
    ;; seeing, and a provisional claim is the watcher speaking.
    (when (eq status 'confirmed)
      (setq merged (plist-put merged :forgotten nil)))
    (org-upwell-save merged)))

(defun org-upwell-unclaim (item heading-id)
  "Take HEADING-ID's claim off ITEM, leaving nothing said either way.

Not a no: the intersection is free to propose it again a minute later.
To say no and have it stay said, use `org-upwell-reject'; to say it of
the thing rather than of one heading, `org-upwell-forget'.

`forget' is reserved for that one: it is the whole thing, everywhere,
and a word that also meant \"this heading stopped considering it\" would
make the stronger act unsayable."
  (let ((claims (org-upwell-claims-remove (plist-get item :claims)
                                          heading-id)))
    (org-upwell-save (plist-put (copy-sequence item) :claims claims))))

(defun org-upwell-reject (item heading-id)
  "Record that ITEM does not belong to HEADING-ID.

The clock intersection runs again every minute and would otherwise
attribute the same trace to the same heading, so a rejection has to be
written down.  It is a person's answer, and `org-upwell-claims-put'
keeps it against later provisional writes."
  (org-upwell-claim item heading-id 'rejected))

(defun org-upwell-forget (item)
  "Forget ITEM: drop its claims and record that it is not to come back.

Rejecting says the thing does not belong to one heading and keeps it.
This says it was not worth recording at all -- a download opened once, a
URL caught by mistake -- and nothing lists it again.

The record is kept, emptied, with `org-upwell-prop-forgotten\=' on it.  It
has to be: the trace log still holds the sighting that minted it and the
intersection runs every minute, so a record deleted at three o\='clock was
minted again four minutes later and the key looked broken.  A no is worth
writing down for exactly the reason a rejection is.

Claiming it confirmed brings it back -- a person\='s yes outranks their
earlier no, and nothing else does."
  (when-let* ((id (plist-get item :id))
              (m (org-upwell-find :id id)))
    (org-upwell-save (plist-put (plist-put (copy-sequence m) :claims nil)
                                :forgotten
                                (format-time-string "%Y-%m-%dT%H:%M:%S%z")))
    t))

(defcustom org-upwell-purge-after 30
  "Days a forgotten record is kept before `org-upwell-purge\=' may erase it.

Long enough that the sighting which minted it has stopped being read.  The
intersection reads today\='s trace log, so a no from last month is holding
back nothing that is still arriving -- and if the thing turns up again
after the no is gone, that is a new sighting and deserves a new record."
  :type 'integer
  :group 'org-upwell)

(defun org-upwell--erase (id)
  "Erase the record with ID from the store.  Return non-nil if one went.

The only thing here that takes a record out of the store rather than
writing something on it.  Forgetting deliberately does not: the no it
leaves behind is what stops the next pass of the intersection minting the
same thing again.  This is for a no that has outlived the sighting it was
answering, and `org-upwell-purge\=' is the one caller."
  (let ((file (org-upwell-file)))
    (when (and id (file-exists-p file))
      (with-current-buffer (find-file-noselect file)
        (org-with-wide-buffer
         (goto-char (point-min))
         (when (re-search-forward
                (concat "^[ \t]*:ID:[ \t]+" (regexp-quote id) "[ \t]*$")
                nil t)
           (org-back-to-heading t)
           (delete-region (point) (org-end-of-subtree t t))
           (unless org-upwell--store-held
             (let ((save-silently t)) (save-buffer)))
           t))))))

;;;###autoload
(defun org-upwell-purge (&optional days)
  "Erase the noes that have outlived what they were answering.

Forgetting leaves a record behind, emptied, saying \"not this, ever\" --
without it the trace log mints the same thing again on the intersection\='s
next pass.  Those pile up, and after a while each one is holding back a
sighting nobody has made for a month.  This is the broom.

DAYS defaults to `org-upwell-purge-after\='.  Nothing else is touched: a
record still holding claims is work, not bookkeeping, and no amount of age
makes it rubbish."
  (interactive)
  (let* ((days (or days org-upwell-purge-after))
         (cutoff (time-subtract (current-time) (days-to-time days)))
         (old (seq-filter
               (lambda (m)
                 (when-let ((when (plist-get m :forgotten)))
                   (ignore-errors
                     (time-less-p (org-upwell--parse-time when) cutoff))))
               (org-upwell-items))))
    (cond
     ((null old)
      (message "org-upwell: no forgotten record is older than %d day%s"
               days (if (= days 1) "" "s"))
      0)
     ((not (yes-or-no-p
            (format "Erase %d forgotten record%s, forgotten over %d day%s ago? "
                    (length old) (if (= 1 (length old)) "" "s")
                    days (if (= days 1) "" "s"))))
      0)
     (t
      (let ((n 0))
        (org-upwell-with-store
         (dolist (m old)
           (when (org-upwell--erase (plist-get m :id))
             (setq n (1+ n)))))
        (message "org-upwell: erased %d forgotten record%s"
                 n (if (= n 1) "" "s"))
        n)))))

(defun org-upwell--parse-time (stamp)
  "Return STAMP, an ISO 8601 string this package wrote, as a time value."
  (encode-time (parse-time-string stamp)))

(defun org-upwell-forgotten-p (item)
  "Return non-nil when ITEM is a record somebody forgot."
  (and (plist-get item :forgotten) t))

(defun org-upwell-live-items ()
  "Every record the store holds except the forgotten ones.

What a listing shows.  `org-upwell-items\=' is the whole walk and is for
asking whether a thing is already known -- a forgotten record still
answers that question, which is the whole of what keeps it forgotten."
  (seq-remove #'org-upwell-forgotten-p (org-upwell-items)))

(defun org-upwell-claimed-to (heading-id)
  "Return the records that claim HEADING-ID, confirmed first.

A rejection is a claim too -- it is written down, so the intersection
stops proposing the same thing every minute -- but it is not something
this heading holds, so it is not returned here."
  (let ((items (seq-filter
                (lambda (m) (memq (org-upwell-claim-status
                                   (plist-get m :claims) heading-id)
                                  '(provisional confirmed)))
                (org-upwell-live-items))))
    (seq-sort
     (lambda (a b)
       (let ((sa (org-upwell-claim-status (plist-get a :claims) heading-id))
             (sb (org-upwell-claim-status (plist-get b :claims) heading-id)))
         (cond
          ((and (eq sa 'confirmed) (not (eq sb 'confirmed))) t)
          ((and (eq sb 'confirmed) (not (eq sa 'confirmed))) nil)
          (t (string< (or (plist-get a :name) "")
                      (or (plist-get b :name) ""))))))
     items)))

(defun org-upwell-heading-id (&optional marker)
  "Return (creating if needed) the org-id of the user heading at MARKER.

One of the two writes this package makes into the user's work files: an
id, so a claim can survive refile.  They already use ids for links.  The
other is `:UPWELL_DIR:\=', which says where the work is done -- and both
happen only where somebody asked for something that needs them."
  (org-with-point-at (or marker (point))
    (org-back-to-heading t)
    (org-id-get-create)))

(provide 'org-upwell-core)

;;; org-upwell-core.el ends here
