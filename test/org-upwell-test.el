;;; org-upwell-test.el --- Tests for org-upwell  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 yoshzucker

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

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Run from the package root:
;;
;;   emacs --batch -Q -L . -l test/org-upwell-test.el \
;;         -f ert-run-tests-batch-and-exit
;;
;; Every test here was checked against a deliberately broken implementation
;; before being kept.  A test that passes either way is not a test.

;;; Code:

(require 'ert)
(require 'cl-lib)
;; Loaded before anything stubs it.  `dired' is an autoload until something
;; calls it, and a test that replaces the autoload has its replacement
;; thrown away the moment the real file loads underneath it.
(require 'dired)
(require 'org)
(require 'org-id)
(require 'org-upwell)
(require 'org-upwell-core)
(require 'org-upwell-trace)
(require 'org-upwell-claim)
(require 'org-upwell-pin)
(require 'org-upwell-bench)
(require 'org-upwell-demo)

(defmacro org-upwell-test--with-dir (&rest body)
  "Run BODY with org-directory and traces pointed at a scratch dir."
  (declare (indent 0))
  `(let* ((dir (file-name-as-directory (make-temp-file "org-upwell" t)))
          (org-directory dir)
          (org-upwell-directory nil)
          (org-agenda-files nil)
          (org-id-track-globally nil)
          (org-id-locations-file (expand-file-name ".org-id-locations" dir))
          (org-upwell-file-name "upwell.org")
          (org-upwell-trace-directory (expand-file-name "trace" dir))
          (org-upwell-review-on-clock-out nil)
          (org-upwell-follow-mode nil)
          (org-upwell--follow-seen nil)
          ;; Global, and `wanted' once any test has shown the bench.  Left
          ;; alone it makes every later test think agenda stole the window.
          (org-upwell--bench-intent nil))
     (make-directory org-upwell-trace-directory t)
     (when-let ((b (get-buffer "*org-upwell*")))
       (dolist (w (get-buffer-window-list b nil t))
         (when (and (window-live-p w) (not (one-window-p)))
           (delete-window w)))
       (kill-buffer b))
     (unwind-protect (progn ,@body)
       ;; Cancelled rather than let-bound away: binding the variable loses
       ;; the handle on the timer, and the draw it holds then fires in the
       ;; middle of whichever test happens to be running.
       (cancel-function-timers #'org-upwell--follow-tick)
       (dolist (b (buffer-list))
         (when (and (buffer-file-name b)
                    (string-prefix-p dir (buffer-file-name b)))
           (with-current-buffer b (set-buffer-modified-p nil))
           (kill-buffer b)))
       (delete-directory dir t))))

(defun org-upwell-test--write-journal (text)
  "Write TEXT to journal.org under `org-directory' and visit it."
  (let ((f (expand-file-name "journal.org" org-directory)))
    (with-temp-file f (insert text))
    (setq org-agenda-files (list f))
    f))

(defun org-upwell-test--write-trace (unix path &optional url)
  "Append one JSONL sample at UNIX seconds for PATH/URL."
  (let ((f (org-upwell-trace-file (seconds-to-time unix))))
    (make-directory (file-name-directory f) t)
    (with-temp-buffer
      (insert (format
               "{\"ts\":%d,\"app\":\"Excel\",\"title\":\"%s\",\"path\":\"%s\",\"url\":\"%s\",\"kind\":\"file\"}\n"
               unix
               (or (and path (file-name-nondirectory path)) "x")
               (or path "")
               (or url "")))
      (append-to-file (point-min) (point-max) f))))

(defun org-upwell-test--two-panes (buffer)
  "Split the frame left and right, put BUFFER on the right and select it.

Return (LEFT . RIGHT).  This is the shape a wide frame is in after
`org-agenda-window-setup' is `reorganize-frame': one pane reading the
entry, one holding the agenda, and the agenda selected."
  (delete-other-windows)
  (let* ((left (selected-window))
         (right (split-window left nil 'right)))
    (set-window-buffer right buffer)
    (select-window right)
    (cons left right)))

(defun org-upwell-test--heading-marker (file &optional n)
  "Return a marker on heading N (1-based, default first) in FILE.

Must not use `org-next-visible-heading' from point-min when the
first line is already a heading: that skips the first heading, and
a test against the wrong entry is how a C-c v bug hides."
  (with-current-buffer (find-file-noselect file)
    (org-mode)
    (goto-char (point-min))
    (unless (org-at-heading-p)
      (re-search-forward org-heading-regexp nil t)
      (goto-char (match-beginning 0)))
    (dotimes (_ (1- (or n 1)))
      (outline-next-heading))
    (point-marker)))

(defun org-upwell-test--marker-at-id (file id)
  "Return a marker on the heading in FILE whose :ID: is ID."
  (with-current-buffer (find-file-noselect file)
    (org-mode)
    (goto-char (point-min))
    (unless (re-search-forward
             (concat "^[ \t]*:ID:[ \t]+" (regexp-quote id) "[ \t]*$")
             nil t)
      (error "org-upwell-test: no heading with id %s in %s" id file))
    (org-back-to-heading t)
    (point-marker)))

;;;; Mint

(ert-deftest org-upwell-test-mint-sharepoint-excel ()
  "A SharePoint :x: link becomes an Excel ofe protocol."
  (should (equal (org-upwell-mint-office
                  "https://contoso.sharepoint.com/:x:/r/sites/a/foo.xlsx")
                 "ms-excel:ofe|u|https://contoso.sharepoint.com/:x:/r/sites/a/foo.xlsx")))

(ert-deftest org-upwell-test-mint-pptx-extension ()
  (should (equal (org-upwell-mint-office "https://files.example/deck.pptx?web=1")
                 "ms-powerpoint:ofe|u|https://files.example/deck.pptx?web=1")))

(ert-deftest org-upwell-test-mint-already-protocol ()
  (should (equal (org-upwell-mint-office "ms-excel:ofe|u|https://x")
                 "ms-excel:ofe|u|https://x")))

(ert-deftest org-upwell-test-mint-ignores-plain-web ()
  (should (null (org-upwell-mint-office "https://example.com/readme")))
  (should (null (org-upwell-mint-office "/tmp/foo.xlsx"))))

;;;; Claims

(ert-deftest org-upwell-test-confirmed-is-not-downgraded ()
  "A later provisional write must not undo a confirmed claim."
  (let ((c (org-upwell-claims-put
            (org-upwell-claims-put nil "abc" 'confirmed)
            "abc" 'provisional)))
    (should (eq 'confirmed (org-upwell-claim-status c "abc")))))

(ert-deftest org-upwell-test-provisional-promotes ()
  (let ((c (org-upwell-claims-put
            (org-upwell-claims-put nil "abc" 'provisional)
            "abc" 'confirmed)))
    (should (eq 'confirmed (org-upwell-claim-status c "abc")))))

(ert-deftest org-upwell-test-claims-point-up ()
  "Claims store the user heading's id, not a path back from the heading."
  (should (equal (org-upwell--format-claims
                  (list (list :id "HEAD-ID" :status 'provisional)))
                 "HEAD-ID|provisional")))

;;;; Store

(ert-deftest org-upwell-test-save-and-find-by-path ()
  (org-upwell-test--with-dir
   (let* ((p (expand-file-name "doc.xlsx" dir)))
     (write-region "x" nil p)
     (org-upwell-save (list :path p :name "doc.xlsx" :provenance "pin"))
     (let ((m (org-upwell-find :path p)))
       (should m)
       (should (equal (plist-get m :name) "doc.xlsx"))
       (should (org-entry-get (plist-get m :marker) org-upwell-prop-flag))))))

(ert-deftest org-upwell-test-save-fills-appearances-does-not-clear ()
  "A trace that knows the path must not wipe a protocol a pin already had."
  (org-upwell-test--with-dir
   (let* ((p (expand-file-name "doc.xlsx" dir))
          (office "ms-excel:ofe|u|https://share/doc.xlsx"))
     (write-region "x" nil p)
     (org-upwell-save (list :path p :office office :name "doc.xlsx"))
     (org-upwell-save (list :path p :name "doc.xlsx" :provenance "trace"))
     (let ((m (org-upwell-find :path p)))
       (should (equal (plist-get m :office) office))))))

(ert-deftest org-upwell-test-unclaimed-until-claimed ()
  (org-upwell-test--with-dir
   (let ((m (org-upwell-save (list :url "https://a.sharepoint.com/:x:/r/f.xlsx"
                                   :name "f.xlsx"))))
     (should (org-upwell-unclaimed-p m))
     (setq m (org-upwell-claim m "HEAD" 'provisional))
     (should-not (org-upwell-unclaimed-p m))
     (should (eq 'provisional
                 (org-upwell-claim-status (plist-get m :claims) "HEAD"))))))

;;;; Resolve after move

(ert-deftest org-upwell-test-resolve-after-rename ()
  "A rename on the same volume keeps the file-id; expand still finds it."
  (org-upwell-test--with-dir
   (let* ((a (expand-file-name "a.txt" dir))
          (sub (expand-file-name "done" dir))
          (b (expand-file-name "a.txt" sub)))
     (write-region "hello" nil a)
     (let ((m (org-upwell-save (list :path a :name "a.txt"))))
       (make-directory sub t)
       (rename-file a b)
       (let ((org-upwell-search-roots (list dir)))
         (let ((app (org-upwell-resolve (org-upwell-find :id (plist-get m :id)))))
           (should (eq (plist-get app :kind) 'path))
           (should (equal (file-truename (plist-get app :value))
                          (file-truename b)))))))))

;;;; Traces and retroactive clocks

(ert-deftest org-upwell-test-trace-point-in-interval ()
  (let* ((from (encode-time 0 0 10 5 9 2026))
         (to (encode-time 0 0 11 5 9 2026))
         (inside (list :ts (floor (float-time (encode-time 0 30 10 5 9 2026)))))
         (edge (list :ts (floor (float-time to))))
         (before (list :ts (floor (float-time (encode-time 0 0 9 5 9 2026))))))
    (should (org-upwell-trace-in-interval-p inside from to))
    (should-not (org-upwell-trace-in-interval-p edge from to))
    (should-not (org-upwell-trace-in-interval-p before from to))))

(ert-deftest org-upwell-test-no-clock-means-unclaimed ()
  "Traces with no overlapping clock become unclaimed, but no heading is guessed."
  (org-upwell-test--with-dir
   (let* ((p (expand-file-name "off-clock.xlsx" dir))
          (now (floor (float-time))))
     (write-region "x" nil p)
     (org-upwell-test--write-trace now p)
     (org-upwell-sync 1)
     (let ((m (org-upwell-find :path p)))
       (should m)
       (should (org-upwell-unclaimed-p m))))))

(ert-deftest org-upwell-test-retroactive-clock-claims-traces ()
  "A clock written after the fact still attributes traces in its interval.

This is foresight's C: the work already happened, the clock lands later."
  (org-upwell-test--with-dir
   (let* ((p (expand-file-name "later.xlsx" dir))
          (now (current-time))
          (from (time-subtract now 3600))
          (to now)
          (mid (time-subtract now 1800))
          journal marker)
     (write-region "x" nil p)
     (setq journal
           (org-upwell-test--write-journal
            "* buy the thing\n:PROPERTIES:\n:ID: BUY-1\n:END:\n"))
     (org-upwell-test--write-trace (floor (float-time mid)) p)
     ;; Before the clock exists, the trace is unclaimed.
     (org-upwell-sync 1)
     (should (org-upwell-unclaimed-p (org-upwell-find :path p)))
     ;; A clock is filled in afterwards, covering the sample.
     (setq marker (org-upwell-test--heading-marker journal))
     (org-with-point-at marker
       (org-clock-find-position nil)
       (insert-before-markers
        "\nCLOCK: " (format-time-string (org-time-stamp-format t t) from)
        "--" (format-time-string (org-time-stamp-format t t) to)))
     (org-upwell-claim-interval marker from to)
     (let ((m (org-upwell-find :path p)))
       (should (eq 'provisional
                   (org-upwell-claim-status (plist-get m :claims)
                                            (org-with-point-at marker
                                              (org-id-get)))))))))

(ert-deftest org-upwell-test-pin-without-heading-is-unclaimed ()
  (org-upwell-test--with-dir
   (let ((p (expand-file-name "manual.pdf" dir)))
     (write-region "x" nil p)
     (cl-letf (((symbol-function 'org-upwell--current-heading-marker)
                (lambda () nil)))
       (let ((m (org-upwell-pin p nil "pin")))
         (should (org-upwell-unclaimed-p m)))))))

(ert-deftest org-upwell-test-pin-to-heading-is-confirmed ()
  (org-upwell-test--with-dir
   (let* ((p (expand-file-name "manual.pdf" dir))
          (journal (org-upwell-test--write-journal
                    "* a project\n:PROPERTIES:\n:ID: PROJ-1\n:END:\n"))
          (marker (org-upwell-test--heading-marker journal)))
     (write-region "x" nil p)
     (let ((m (org-upwell-pin p marker "drop")))
       (should (eq 'confirmed
                   (org-upwell-claim-status (plist-get m :claims) "PROJ-1")))))))

(ert-deftest org-upwell-test-dnd-returns-private ()
  "A drop must not be reported as a move."
  (org-upwell-test--with-dir
   (let ((p (expand-file-name "dropped.txt" dir)))
     (write-region "x" nil p)
     (should (eq 'private
                 (org-upwell-dnd-file (concat "file://" p) 'move)))
     (should (file-exists-p p)))))

(ert-deftest org-upwell-test-claimed-to-returns-only-that-heading ()
  (org-upwell-test--with-dir
   (let ((a (org-upwell-save (list :url "https://a.sharepoint.com/:x:/r/a.xlsx"
                                   :name "a.xlsx")))
         (b (org-upwell-save (list :url "https://a.sharepoint.com/:x:/r/b.xlsx"
                                   :name "b.xlsx"))))
     (org-upwell-claim a "ONE" 'confirmed)
     (org-upwell-claim b "TWO" 'provisional)
     (should (equal (mapcar (lambda (m) (plist-get m :name))
                            (org-upwell-claimed-to "ONE"))
                    '("a.xlsx")))
     (should-not (seq-find (lambda (m) (equal (plist-get m :name) "b.xlsx"))
                           (org-upwell-claimed-to "ONE"))))))

(ert-deftest org-upwell-test-one-file-two-headings ()
  "A single thing can be claimed by two headings."
  (org-upwell-test--with-dir
   (let ((m (org-upwell-save (list :url "https://a.sharepoint.com/:x:/r/shared.xlsx"
                                   :name "shared.xlsx"))))
     (org-upwell-claim m "H1" 'confirmed)
     (org-upwell-claim (org-upwell-find :name "shared.xlsx") "H2" 'confirmed)
     (setq m (org-upwell-find :name "shared.xlsx"))
     (should (eq 'confirmed (org-upwell-claim-status (plist-get m :claims) "H1")))
     (should (eq 'confirmed (org-upwell-claim-status (plist-get m :claims) "H2")))
     (should (equal '("shared.xlsx")
                    (mapcar (lambda (x) (plist-get x :name))
                            (org-upwell-claimed-to "H1"))))
     (should (equal '("shared.xlsx")
                    (mapcar (lambda (x) (plist-get x :name))
                            (org-upwell-claimed-to "H2")))))))

(ert-deftest org-upwell-test-inherit-copies-provisionally ()
  "The primitive: copied provisionally, and what the other heading had
settled is left as it was.  Whether anything calls it automatically is a
separate question -- see the two tests below."
  (org-upwell-test--with-dir
   (let ((m (org-upwell-save (list :url "https://a.sharepoint.com/:x:/r/deck.pptx"
                                   :name "deck.pptx"))))
     (org-upwell-claim m "DONE-HEAD" 'confirmed)
     (org-upwell-inherit-to-heading "DONE-HEAD" "NEXT-HEAD")
     (setq m (org-upwell-find :name "deck.pptx"))
     (should (eq 'confirmed
                 (org-upwell-claim-status (plist-get m :claims) "DONE-HEAD")))
     (should (eq 'provisional
                 (org-upwell-claim-status (plist-get m :claims) "NEXT-HEAD"))))))

(ert-deftest org-upwell-test-nothing-is-inherited-without-being-asked ()
  "Drawing a bench is what asking to *look* does, and the last bench drawn
is what the automatic copy triggered on -- so glancing at one heading and
then clocking another copied the first one's whole set onto the second,
with nothing on the screen to say it had happened."
  (org-upwell-test--with-dir
    (let* ((file (org-upwell-test--write-journal
                  "* NEXT One\n:PROPERTIES:\n:ID: A\n:END:\n* NEXT Two\n:PROPERTIES:\n:ID: B\n:END:\n"))
           (b (org-upwell-test--marker-at-id file "B")))
      (org-upwell-claim (org-upwell-save (list :url "https://x/deck.pptx"
                                               :name "deck.pptx"))
                        "A" 'confirmed)
      (let ((org-upwell-last-bench-id "A"))
        ;; the default
        (org-upwell--inherit-from-last-bench b)
        (should-not (org-upwell-claimed-to "B"))
        ;; and the mechanism is still there for anybody who wants it
        (let ((org-upwell-inherit-on-clock-in t))
          (org-upwell--inherit-from-last-bench b))
        (should (equal '("deck.pptx")
                       (mapcar (lambda (m) (plist-get m :name))
                               (org-upwell-claimed-to "B"))))))))

(ert-deftest org-upwell-test-copy-from-leaves-what-was-settled ()
  "Copying twice costs nothing, and copying onto a tidied heading does not
undo the tidying."
  (org-upwell-test--with-dir
    (let* ((file (org-upwell-test--write-journal
                  "* NEXT One\n:PROPERTIES:\n:ID: A\n:END:\n* NEXT Two\n:PROPERTIES:\n:ID: B\n:END:\n"))
           (a (org-upwell-test--marker-at-id file "A"))
           (b (org-upwell-test--marker-at-id file "B")))
      (dolist (name '("keep.txt" "drop.txt" "new.txt"))
        (org-upwell-claim (org-upwell-save (list :url (concat "https://x/" name)
                                                 :name name))
                          "A" 'confirmed))
      ;; B has already said yes to one and no to another
      (org-upwell-claim (org-upwell-find :name "keep.txt") "B" 'confirmed)
      (org-upwell-reject (org-upwell-find :name "drop.txt") "B")
      (org-with-point-at b
        (should (= 1 (org-upwell-copy-from a))))
      (let ((m (lambda (name) (org-upwell-claim-status
                               (plist-get (org-upwell-find :name name) :claims)
                               "B"))))
        (should (eq 'confirmed (funcall m "keep.txt")))
        (should (eq 'rejected (funcall m "drop.txt")))
        (should (eq 'provisional (funcall m "new.txt"))))
      ;; and again is a no-op
      (org-with-point-at b
        (should (= 0 (org-upwell-copy-from a)))))))

(ert-deftest org-upwell-test-copy-from-refuses-this-heading ()
  "Copying a heading onto itself is not a thing somebody meant to ask for."
  (org-upwell-test--with-dir
    (let* ((file (org-upwell-test--write-journal
                  "* NEXT One\n:PROPERTIES:\n:ID: A\n:END:\n"))
           (a (org-upwell-test--marker-at-id file "A")))
      (org-with-point-at a
        (should-error (org-upwell-copy-from a) :type 'user-error)))))

(ert-deftest org-upwell-test-bench-split-side-follows-the-host-width ()
  "Side by side only where Emacs itself would split side by side."
  (org-upwell-test--with-dir
   (delete-other-windows)
   (let ((full (window-total-width (selected-window))))
     (let ((split-width-threshold full))
       (should (eq 'right (org-upwell--bench-split-side (selected-window)))))
     (let ((split-width-threshold (1+ full)))
       (should (eq 'below (org-upwell--bench-split-side (selected-window)))))
     ;; Nil disables side-by-side splitting everywhere in Emacs.
     (let ((split-width-threshold nil))
       (should (eq 'below (org-upwell--bench-split-side (selected-window))))))))

(ert-deftest org-upwell-test-bench-split-side-defaults-to-the-host ()
  "Omitting the window must consult the host, not the frame."
  (org-upwell-test--with-dir
   (delete-other-windows)
   (split-window (selected-window) nil 'right)
   (should (eq (org-upwell--bench-split-side)
               (org-upwell--bench-split-side
                (org-upwell--bench-host-window))))))

(ert-deftest org-upwell-test-bench-host-window-is-not-the-caller ()
  "The pane the bench was asked from keeps its size; another gives way."
  (org-upwell-test--with-dir
   (delete-other-windows)
   (let ((other (split-window (selected-window) nil 'right)))
     (should (eq other (org-upwell--bench-host-window)))
     (select-window other)
     (should-not (eq other (org-upwell--bench-host-window))))
   (delete-other-windows)
   ;; One window is the only offer there is.
   (should (eq (selected-window) (org-upwell--bench-host-window)))))

(ert-deftest org-upwell-test-bench-splits-a-window-not-the-root ()
  "A bench beside an agenda must not leave a quarter, a quarter and a half.

Splitting `frame-root-window' pushed both panes already on the frame
into whatever half was left over.  The pane the bench was asked from
keeps its width *and* its height; the other one pays for the strip."
  (org-upwell-test--with-dir
   (let* ((file (org-upwell-test--write-journal
                 "* NEXT Task\n:PROPERTIES:\n:ID: T1\n:END:\n"))
          (mk (org-upwell-test--heading-marker file))
          (panes (org-upwell-test--two-panes (marker-buffer mk)))
          (left (car panes))
          (right (cdr panes))
          (lw (window-total-width left))
          (lh (window-total-height left))
          (rw (window-total-width right))
          (rh (window-total-height right))
          ;; Force the strip underneath, so a root split would show up
          ;; as the caller losing height rather than losing width.
          (split-width-threshold (1+ (max lw rw))))
     (org-upwell--bench-draw (org-upwell-domain mk))
     (should (get-buffer-window "*org-upwell*" nil))
     (should (= rw (window-total-width right)))
     (should (= rh (window-total-height right)))
     (should (= lw (window-total-width left)))
     (should (< (window-total-height left) lh)))))

(ert-deftest org-upwell-test-bench-hosts-a-window-other-than-the-caller ()
  "The strip is cut out of the pane that was not being read."
  (org-upwell-test--with-dir
   (let* ((file (org-upwell-test--write-journal
                 "* NEXT Task\n:PROPERTIES:\n:ID: T1\n:END:\n"))
          (mk (org-upwell-test--heading-marker file))
          (panes (org-upwell-test--two-panes (marker-buffer mk)))
          (left (car panes))
          (right (cdr panes))
          (split-width-threshold (1+ (window-total-width left))))
     (org-upwell--bench-draw (org-upwell-domain mk))
     (let ((bench (get-buffer-window "*org-upwell*" nil)))
       (should (window-live-p bench))
       (should (eq left (window-in-direction 'above bench)))
       (should-not (eq right (window-in-direction 'above bench)))))))

(ert-deftest org-upwell-test-heading-marker-is-the-first-heading ()
  "The helper must land on the first star, not skip it."
  (org-upwell-test--with-dir
   (let ((file (org-upwell-test--write-journal
                "* NEXT Photos\n:PROPERTIES:\n:ID: DROP\n:END:\n* NEXT Quotes\n:PROPERTIES:\n:ID: Q\n:END:\n")))
     (should (equal "DROP"
                    (org-with-point-at (org-upwell-test--heading-marker file)
                      (org-id-get))))
     (should (equal "Q"
                    (org-with-point-at (org-upwell-test--heading-marker file 2)
                      (org-id-get)))))))

(ert-deftest org-upwell-test-bench-opens-nothing ()
  "Which files a heading has is a question, and the answer is a list.

Expand used to open up to `org-upwell-bench-open-max\=' of them before anybody
had seen what they were -- with an opener that hands a path to the OS,
that is eight applications taking the screen.  Opening is a second act,
from the bench."
  (org-upwell-test--with-dir
   (let* ((file (org-upwell-test--write-journal
                 "* NEXT Task\n:PROPERTIES:\n:ID: T1\n:END:\n"))
          (opened 0))
     (dolist (name '("a.txt" "b.txt" "c.txt"))
       (let ((p (expand-file-name name dir)))
         (write-region "x" nil p)
         (org-upwell-claim
          (org-upwell-save (list :path p :name name :provenance "pin"))
          "T1" 'confirmed)))
     (cl-letf (((symbol-function 'org-upwell-open)
                (lambda (&rest _) (setq opened (1+ opened)))))
       (org-upwell-bench (org-upwell-test--heading-marker file)))
     (should (= 0 opened))
     ;; and what it did instead is show them
     (should (get-buffer "*org-upwell*"))
     (with-current-buffer "*org-upwell*"
       (dolist (name '("a.txt" "b.txt" "c.txt"))
         (goto-char (point-min))
         (should (search-forward name nil t)))))))

(ert-deftest org-upwell-test-bench-answers-after-q ()
  "`q\=' dismissed the listing; asking for it again is asking for it again.

It declined once, from the days when expand opened the files and the
listing was a side effect.  Now the listing is the whole answer, so
declining would make C-c v do nothing at all."
  (org-upwell-test--with-dir
   (let ((file (org-upwell-test--write-journal
                "* NEXT Task\n:PROPERTIES:\n:ID: T1\n:END:\n")))
     (let ((org-upwell--bench-intent 'dismissed))
       (org-upwell-bench (org-upwell-test--heading-marker file))
       (should (get-buffer "*org-upwell*"))
       (should (eq org-upwell--bench-intent 'wanted))))))

(ert-deftest org-upwell-test-bench-switches-a-showing-one ()
  "C-c v on another heading must redraw the bench if it is already up.

The demo opens File the photos.  Expanding Compare the three quotes
must not leave the empty drop list on screen.  A test that only
checks expand does not *create* a bench cannot see this."
  (org-upwell-test--with-dir
   (let* ((file (org-upwell-test--write-journal
                 "* NEXT Photos\n:PROPERTIES:\n:ID: DROP\n:END:\n* NEXT Quotes\n:PROPERTIES:\n:ID: Q\n:END:\n"))
          (drop (org-upwell-test--marker-at-id file "DROP"))
          (quotes (org-upwell-test--marker-at-id file "Q")))
     (org-upwell-save (list :name "quote.csv" :url "https://x/q.csv"))
     (org-upwell-claim (org-upwell-find :name "quote.csv") "Q" 'confirmed)
     (org-upwell--bench-draw (org-upwell-domain drop))
     (with-current-buffer "*org-upwell*"
       (should (equal "DROP" (plist-get org-upwell-bench-domain :id)))
       (should-not (plist-get org-upwell-bench-domain :items)))
     (cl-letf (((symbol-function 'org-upwell-open) #'ignore)
               ((symbol-function 'org-upwell--open-url) #'ignore))
       (org-upwell-bench quotes))
     (with-current-buffer "*org-upwell*"
       (should (equal "Q" (plist-get org-upwell-bench-domain :id)))
       (should (equal '("quote.csv")
                      (mapcar (lambda (m) (plist-get m :name))
                              (plist-get org-upwell-bench-domain :items))))))))

(ert-deftest org-upwell-test-heading-identity-stable-inside-heading ()
  "Motion inside a heading is not a follow change."
  (org-upwell-test--with-dir
   (let ((file (org-upwell-test--write-journal
                "* NEXT One\n:PROPERTIES:\n:ID: A\n:END:\nbody\nmore\n* NEXT Two\n:PROPERTIES:\n:ID: B\n:END:\n")))
     (with-current-buffer (find-file-noselect file)
       (org-mode)
       (goto-char (point-min))
       (let ((id (org-upwell--heading-identity)))
         (should (equal id "A"))
         (forward-line 2)
         (should (equal id (org-upwell--heading-identity)))
         (re-search-forward "^\\* NEXT Two" nil t)
         (should (equal (org-upwell--heading-identity) "B")))))))

(ert-deftest org-upwell-test-bench-unmark-all ()
  "U clears every mark, with no prompt."
  (org-upwell-test--with-dir
   (let* ((file (org-upwell-test--write-journal
                 "* NEXT Task\n:PROPERTIES:\n:ID: T1\n:END:\n"))
          (mk (org-upwell-test--heading-marker file)))
     (org-upwell-save (list :name "a.xlsx" :path "/tmp/a.xlsx"))
     (org-upwell-claim (org-upwell-find :name "a.xlsx") "T1" 'confirmed)
     (org-upwell-save (list :name "b.xlsx" :path "/tmp/b.xlsx"))
     (org-upwell-claim (org-upwell-find :name "b.xlsx") "T1" 'confirmed)
     (org-upwell--bench-draw (org-upwell-domain mk))
     (with-current-buffer "*org-upwell*"
       (setq org-upwell-bench-marked
             (mapcar (lambda (m) (plist-get m :id))
                     (plist-get org-upwell-bench-domain :items)))
       (should org-upwell-bench-marked)
       (org-upwell-bench-unmark-all)
       (should (null org-upwell-bench-marked))))))

(ert-deftest org-upwell-test-demo-does-not-touch-real-store ()
  "Invented quotes live in the demo directory, not in the real upwell.org."
  (org-upwell-test--with-dir
   (let ((org-upwell-demo-directory (expand-file-name "demo" dir)))
     (org-upwell-save (list :url "https://real.example/x.xlsx"
                            :name "real.xlsx"))
     (org-upwell-demo-regenerate)
     (should (file-exists-p
              (expand-file-name "projects.org" org-upwell-demo-directory)))
     (should (file-exists-p
              (expand-file-name "files/quote-acme.csv"
                                org-upwell-demo-directory)))
     (let ((org-upwell-directory org-upwell-demo-directory))
       (should (org-upwell-find :name "quote-acme.csv"))
       (should (org-upwell-claimed-to org-upwell-demo-id-quotes)))
     (should (org-upwell-find :name "real.xlsx"))
     (should-not (org-upwell-find :name "quote-acme.csv")))))

(ert-deftest org-upwell-test-store-writes-upwell-properties ()
  "The store's flag and path are the UPWELL_* properties, in upwell.org."
  (org-upwell-test--with-dir
   (let ((p (expand-file-name "a.xlsx" dir)))
     (write-region "x" nil p)
     (org-upwell-save (list :path p :name "a.xlsx"))
     (should (equal (file-name-nondirectory (org-upwell-file)) "upwell.org"))
     (org-with-point-at (plist-get (org-upwell-find :path p) :marker)
       (should (org-entry-get (point) "UPWELL"))
       (should (equal (org-entry-get (point) "UPWELL_PATH") p))
       (should (equal (org-entry-get (point) org-upwell-prop-path) p))))))

(ert-deftest org-upwell-test-unclaim-drops-only-that-heading ()
  (org-upwell-test--with-dir
   (let ((m (org-upwell-save (list :url "https://a.sharepoint.com/:x:/r/x.xlsx"
                                   :name "x.xlsx"))))
     (org-upwell-claim m "H1" 'confirmed)
     (org-upwell-claim (org-upwell-find :name "x.xlsx") "H2" 'confirmed)
     (org-upwell-unclaim (org-upwell-find :name "x.xlsx") "H1")
     (setq m (org-upwell-find :name "x.xlsx"))
     (should-not (org-upwell-claim-status (plist-get m :claims) "H1"))
     (should (eq 'confirmed (org-upwell-claim-status (plist-get m :claims) "H2"))))))

(ert-deftest org-upwell-test-current-heading-marker-from-org ()
  (org-upwell-test--with-dir
   (let ((file (org-upwell-test--write-journal
                "* NEXT Photos\n:PROPERTIES:\n:ID: DROP\n:END:\n* NEXT Quotes\n:PROPERTIES:\n:ID: Q\n:END:\n")))
     (with-current-buffer (find-file-noselect file)
       (org-mode)
       (goto-char (org-upwell-test--marker-at-id file "Q"))
       (should (equal "Q"
                      (org-with-point-at (org-upwell--current-heading-marker)
                        (org-id-get))))))))

(ert-deftest org-upwell-test-pin-from-bench-claims-the-shown-heading ()
  "A drop on the bench must claim the heading the bench is showing,
not whatever Org buffer happens to be selected."
  (org-upwell-test--with-dir
   (let* ((file (org-upwell-test--write-journal
                 "* NEXT Photos\n:PROPERTIES:\n:ID: DROP\n:END:\n* NEXT Quotes\n:PROPERTIES:\n:ID: Q\n:END:\n"))
          (p (expand-file-name "shot.jpg" dir)))
     (write-region "x" nil p)
     (org-upwell--bench-draw (org-upwell-domain
                        (org-upwell-test--marker-at-id file "DROP")))
     (with-current-buffer "*org-upwell*"
       (let ((m (org-upwell-pin p nil "drop")))
         (should (eq 'confirmed
                     (org-upwell-claim-status (plist-get m :claims) "DROP")))
         (should-not (org-upwell-claim-status (plist-get m :claims) "Q")))))))

(ert-deftest org-upwell-test-maybe-refresh-is-silent-when-bench-is-hidden ()
  (org-upwell-test--with-dir
   (let ((file (org-upwell-test--write-journal
                "* NEXT Task\n:PROPERTIES:\n:ID: T1\n:END:\n"))
         (called nil))
     (cl-letf (((symbol-function 'org-upwell--bench-draw)
                (lambda (&rest _) (setq called t))))
       (org-upwell--maybe-refresh-bench
        (org-upwell-test--heading-marker file)))
     (should-not called))))

(ert-deftest org-upwell-test-follow-draw-skips-the-same-heading ()
  "j/k inside a heading must not rebuild the bench."
  (org-upwell-test--with-dir
   (let ((file (org-upwell-test--write-journal
                "* NEXT One\n:PROPERTIES:\n:ID: A\n:END:\nbody\n* NEXT Two\n:PROPERTIES:\n:ID: B\n:END:\n"))
         (n 0))
     (setq org-upwell--follow-seen "A")
     (cl-letf (((symbol-function 'org-upwell--bench-draw)
                (lambda (&rest _) (setq n (1+ n)))))
       (org-upwell--follow-draw (org-upwell-test--marker-at-id file "A"))
       (should (= n 0))
       (org-upwell--follow-draw (org-upwell-test--marker-at-id file "B"))
       (should (= n 1))))))

(ert-deftest org-upwell-test-bench-quit-deletes-the-window ()
  "q must remove the strip, not bury the buffer in that pane."
  (org-upwell-test--with-dir
   (let ((file (org-upwell-test--write-journal
                "* NEXT Task\n:PROPERTIES:\n:ID: T1\n:END:\n")))
     (org-upwell--bench-draw
      (org-upwell-domain (org-upwell-test--heading-marker file)))
     (should (get-buffer-window "*org-upwell*" nil))
     (org-upwell-bench-quit)
     (should-not (get-buffer-window "*org-upwell*" nil)))))

(ert-deftest org-upwell-test-follow-quit-does-not-split-again ()
  "q with follow on must not cut another strip out of the frame.

The old `quit-window' left a pane, and follow treated a hidden
bench as a heading change, so each q split the root once more."
  (org-upwell-test--with-dir
   (let* ((file (org-upwell-test--write-journal
                 "* NEXT One\n:PROPERTIES:\n:ID: A\n:END:\n* NEXT Two\n:PROPERTIES:\n:ID: B\n:END:\n"))
          (a (org-upwell-test--marker-at-id file "A"))
          (orig (symbol-function 'split-window))
          (n 0))
     (cl-letf (((symbol-function 'split-window)
                (lambda (&optional window size side pixelwise)
                  (setq n (1+ n))
                  (funcall orig window size side pixelwise))))
       (org-upwell-follow-mode -1)
       (setq org-upwell--follow-seen nil)
       (org-upwell--follow-draw a)
       (let ((after-show n))
         (should (get-buffer-window "*org-upwell*" nil))
         (org-upwell-bench-quit)
         ;; The command after q -- j on the same heading -- used to
         ;; treat the hidden bench as a change and split the root.
         (let ((org-upwell-follow-mode t)
               (org-upwell-follow-delay nil)
               (this-command 'next-line))
           (with-current-buffer (marker-buffer a)
             (org-mode)
             (goto-char a)
             (org-upwell--follow-update)))
         (should-not (get-buffer-window "*org-upwell*" nil))
         (should (= n after-show)))))))

(ert-deftest org-upwell-test-a-run-of-headings-costs-one-draw ()
  "Held-down motion asked for a draw every heading it passed through.  Each
one reads the store and lays out a window, the keys go on arriving, and
point appears to jump in the buffer being read.  What is wanted is the
heading stopped at, and one draw of it."
  (org-upwell-test--with-dir
    (let* ((file (org-upwell-test--write-journal
                  (concat "* NEXT One\n:PROPERTIES:\n:ID: A\n:END:\n"
                          "* NEXT Two\n:PROPERTIES:\n:ID: B\n:END:\n"
                          "* NEXT Three\n:PROPERTIES:\n:ID: C\n:END:\n")))
           (drawn 0))
      (cl-letf (((symbol-function 'org-upwell--bench-draw)
                 (lambda (_d) (setq drawn (1+ drawn)))))
        (let ((org-upwell-follow-mode t)
              (org-upwell-follow-delay 0.2)
              (this-command 'next-line))
          (with-current-buffer (find-file-noselect file)
            (org-mode)
            (dolist (id '("A" "B" "C"))
              (goto-char (org-upwell-test--marker-at-id file id))
              (org-upwell--follow-update))
            (should (= 0 drawn))
            (should (timerp org-upwell--follow-timer))
            (should (eq #'org-upwell--follow-tick
                        (timer--function org-upwell--follow-timer)))
            ;; One waiting draw, not one per heading passed: each command
            ;; cancels the last.  Three left waiting would be three draws
            ;; the moment the keys stopped, which is the thing complained of.
            (should (= 1 (seq-count (lambda (tm)
                                      (eq (timer--function tm)
                                          #'org-upwell--follow-tick))
                                    timer-idle-list)))
            (org-upwell--follow-tick)
            (should (= 1 drawn))
            (should (equal "C" org-upwell--follow-seen))))))))

(ert-deftest org-upwell-test-the-wait-reads-where-point-ended-up ()
  "The draw was put off because more motion was expected, so the place it
draws is the one point is on when it runs -- not the one it was asked
from, which by then is a heading gone past."
  (org-upwell-test--with-dir
    (let ((file (org-upwell-test--write-journal
                 (concat "* NEXT One\n:PROPERTIES:\n:ID: A\n:END:\n"
                         "* NEXT Two\n:PROPERTIES:\n:ID: B\n:END:\n")))
          (seen nil))
      (cl-letf (((symbol-function 'org-upwell--bench-draw)
                 (lambda (d) (setq seen (plist-get d :id)))))
        (let ((org-upwell-follow-mode t)
              (org-upwell-follow-delay 0.2)
              (this-command 'next-line))
          (with-current-buffer (find-file-noselect file)
            (org-mode)
            (goto-char (org-upwell-test--marker-at-id file "A"))
            (org-upwell--follow-update)
            (goto-char (org-upwell-test--marker-at-id file "B"))
            (org-upwell--follow-tick)
            (should (equal "B" seen))))))))

(ert-deftest org-upwell-test-turning-follow-off-cancels-the-waiting-draw ()
  "Off means the window goes.  A draw still waiting would put it back a
fifth of a second later, which reads as the mode not having a switch."
  (org-upwell-test--with-dir
    (let ((file (org-upwell-test--write-journal
                 "* NEXT One\n:PROPERTIES:\n:ID: A\n:END:\n")))
      (unwind-protect
          (let ((org-upwell-follow-delay 0.2)
                (this-command 'next-line))
            (org-upwell-follow-mode 1)
            (with-current-buffer (find-file-noselect file)
              (org-mode)
              (goto-char (org-upwell-test--marker-at-id file "A"))
              (org-upwell--follow-update)
              (should (timerp org-upwell--follow-timer))
              (let ((waiting org-upwell--follow-timer))
                (org-upwell-follow-mode -1)
                (should-not org-upwell--follow-timer)
                (should-not (memq waiting timer-idle-list)))))
        (org-upwell-follow-mode -1)))))

(ert-deftest org-upwell-test-follow-after-quit-still-tracks-a-new-heading ()
  "Dismissing the bench must not disable follow: a new heading still draws."
  (org-upwell-test--with-dir
   (let* ((file (org-upwell-test--write-journal
                 "* NEXT One\n:PROPERTIES:\n:ID: A\n:END:\n* NEXT Two\n:PROPERTIES:\n:ID: B\n:END:\n"))
          (a (org-upwell-test--marker-at-id file "A"))
          (b (org-upwell-test--marker-at-id file "B"))
          (orig (symbol-function 'split-window))
          (n 0))
     (cl-letf (((symbol-function 'split-window)
                (lambda (&optional window size side pixelwise)
                  (setq n (1+ n))
                  (funcall orig window size side pixelwise))))
       (setq org-upwell--follow-seen nil)
       (org-upwell--follow-draw a)
       (org-upwell-bench-quit)
       (should-not (get-buffer-window "*org-upwell*" nil))
       (let ((after-quit n)
             (org-upwell-follow-mode t)
             (this-command 'next-line))
         (org-upwell--follow-draw b)
         (should (get-buffer-window "*org-upwell*" nil))
         (should (= n (1+ after-quit))))))))

(ert-deftest org-upwell-test-demo-quotes-heading-shows-every-column ()
  "The demo is what somebody checks the bench against, so it has to have
one of everything the bench can say: both sections, and a form column
with more than one answer in it."
  (org-upwell-test--with-dir
   (let ((org-upwell-demo-directory (expand-file-name "demo" dir)))
     (org-upwell-demo-regenerate)
     (let ((org-upwell-directory org-upwell-demo-directory)
           (file (expand-file-name "projects.org" org-upwell-demo-directory)))
       (should (equal '("Vendor day deck" "Vendor list" "brief.txt"
                        "files" "kickoff.pptx" "quote-acme.csv"
                        "quote-beta.txt" "shared")
                      (sort (mapcar (lambda (m) (plist-get m :name))
                                    (plist-get (org-upwell-domain
                                                (org-upwell-test--marker-at-id
                                                 file org-upwell-demo-id-quotes))
                                               :items))
                            #'string<)))))))

(ert-deftest org-upwell-test-demo-bench-switches-from-drop-to-quotes ()
  "The path the demo teaches: bench opens on File the photos, C-c v on
Compare the three quotes must put the quotes on the bench."
  (org-upwell-test--with-dir
   (let ((org-upwell-demo-directory (expand-file-name "demo" dir)))
     (org-upwell-demo-regenerate)
     (let* ((org-upwell-directory org-upwell-demo-directory)
            (org-upwell-bench-open-max 0)
            (org-upwell-bench-open-location nil)
            (file (expand-file-name "projects.org" org-upwell-demo-directory))
            (drop (org-upwell-test--marker-at-id file org-upwell-demo-id-drop))
            (quotes (org-upwell-test--marker-at-id
                     file org-upwell-demo-id-quotes)))
       (org-upwell--bench-draw (org-upwell-domain drop))
       (with-current-buffer "*org-upwell*"
         (should (equal org-upwell-demo-id-drop
                        (plist-get org-upwell-bench-domain :id))))
       (org-upwell-bench quotes)
       (with-current-buffer "*org-upwell*"
         (should (equal org-upwell-demo-id-quotes
                        (plist-get org-upwell-bench-domain :id)))
         (should (seq-find (lambda (m) (equal (plist-get m :name)
                                              "quote-acme.csv"))
                           (plist-get org-upwell-bench-domain :items))))))))

(ert-deftest org-upwell-test-create-uses-upwell-dir-when-set ()
  (org-upwell-test--with-dir
   (let* ((pool (expand-file-name "pool" dir))
          (file (org-upwell-test--write-journal
                 (concat "* NEXT Task\n:PROPERTIES:\n:ID: T1\n:UPWELL_DIR: "
                         pool "\n:END:\n")))
          (marker (org-upwell-test--heading-marker file)))
     (make-directory pool t)
     (cl-letf (((symbol-function 'org-upwell--current-heading-marker)
                (lambda () marker)))
       (let ((m (org-upwell-create 'txt)))
         (should (string-prefix-p (file-truename pool)
                                  (file-truename (plist-get m :path))))
         (should (eq 'confirmed
                     (org-upwell-claim-status (plist-get m :claims) "T1"))))))))

;;;; Claims a person settled

(ert-deftest org-upwell-test-unclaim-removes-the-last-claim ()
  "Taking the only claim off must actually take it off.

`org-upwell-save' fills in appearances a caller omitted, and claims
were caught by that rule: an empty list read as \"omitted\" and the
claim came straight back, so review's `n' was a silent no-op."
  (org-upwell-test--with-dir
   (let ((m (org-upwell-save (list :url "https://a.sharepoint.com/:x:/r/a.xlsx"
                                   :name "a.xlsx"))))
     (org-upwell-claim m "H1" 'confirmed)
     (org-upwell-unclaim (org-upwell-find :name "a.xlsx") "H1")
     (setq m (org-upwell-find :name "a.xlsx"))
     (should (null (plist-get m :claims)))
     (should (org-upwell-unclaimed-p m)))))

(ert-deftest org-upwell-test-rejected-is-not-a-claim-on-the-heading ()
  "A rejection is stored, but the file is not on the heading."
  (org-upwell-test--with-dir
   (let ((m (org-upwell-save (list :url "https://a.sharepoint.com/:x:/r/b.xlsx"
                                   :name "b.xlsx"))))
     (org-upwell-claim m "H1" 'provisional)
     (org-upwell-reject (org-upwell-find :name "b.xlsx") "H1")
     (setq m (org-upwell-find :name "b.xlsx"))
     (should (eq 'rejected (org-upwell-claim-status (plist-get m :claims) "H1")))
     (should-not (org-upwell-claimed-to "H1"))
     (should (org-upwell-unclaimed-p m))
     ;; Written down, so it survives a round trip through upwell.org.
     (should (equal "H1|rejected"
                    (org-with-point-at (plist-get m :marker)
                      (org-entry-get (point) org-upwell-prop-claims)))))))

(ert-deftest org-upwell-test-rejected-is-not-downgraded ()
  "A later intersection must not put a rejected file back."
  (let ((c (org-upwell-claims-put
            (org-upwell-claims-put nil "abc" 'rejected)
            "abc" 'provisional)))
    (should (eq 'rejected (org-upwell-claim-status c "abc"))))
  ;; A person may still change their mind.
  (let ((c (org-upwell-claims-put
            (org-upwell-claims-put nil "abc" 'rejected)
            "abc" 'confirmed)))
    (should (eq 'confirmed (org-upwell-claim-status c "abc")))))

(ert-deftest org-upwell-test-rejected-survives-a-sync ()
  "The timer runs the intersection again every minute.  Saying no once
has to be enough."
  (org-upwell-test--with-dir
   (let* ((p (expand-file-name "work.xlsx" dir))
          (now (current-time))
          (from (time-subtract now 3600)))
     (write-region "x" nil p)
     (org-upwell-test--write-journal
      (concat "* NEXT Task\n:PROPERTIES:\n:ID: T1\n:END:\n:LOGBOOK:\nCLOCK: "
              (format-time-string (org-time-stamp-format t t) from) "--"
              (format-time-string (org-time-stamp-format t t) now)
              "\n:END:\n"))
     (org-upwell-test--write-trace
      (floor (float-time (time-subtract now 1800))) p)
     (org-upwell-sync 1)
     (should (eq 'provisional
                 (org-upwell-claim-status
                  (plist-get (org-upwell-find :path p) :claims) "T1")))
     (org-upwell-reject (org-upwell-find :path p) "T1")
     (let ((writes 0)
           (orig (symbol-function 'org-upwell-save)))
       (cl-letf (((symbol-function 'org-upwell-save)
                  (lambda (item)
                    (when (equal (plist-get item :path) p)
                      (setq writes (1+ writes)))
                    (funcall orig item))))
         (org-upwell-sync 1))
       ;; The timer runs a sync a minute.  An answer already given is
       ;; read, not written back three times over.
       (should (= writes 1)))
     (should (eq 'rejected
                 (org-upwell-claim-status
                  (plist-get (org-upwell-find :path p) :claims) "T1")))
     (should-not (org-upwell-claimed-to "T1")))))

;;;; Clocks that were never closed

(ert-deftest org-upwell-test-open-clock-is-ignored-unless-running ()
  "A clock somebody forgot to close is not work still going on.

Read as running, a CLOCK line opened in June hands every file of today
to a heading nobody has touched since."
  (org-upwell-test--with-dir
   (org-upwell-test--write-journal
    (concat "* NEXT Stale\n:PROPERTIES:\n:ID: S1\n:END:\n:LOGBOOK:\nCLOCK: "
            (format-time-string (org-time-stamp-format t t)
                                (time-subtract (current-time) (days-to-time 90)))
            "\n:END:\n"))
   (should-not (org-upwell-clock-segments 1))))

(ert-deftest org-upwell-test-open-clock-counts-while-it-is-running ()
  "The one open CLOCK that is the running clock is still closed at now."
  (org-upwell-test--with-dir
   (let* ((start (time-subtract (current-time) 1800))
          (journal (org-upwell-test--write-journal
                    (concat "* NEXT Live\n:PROPERTIES:\n:ID: L1\n:END:\n"
                            ":LOGBOOK:\nCLOCK: "
                            (format-time-string (org-time-stamp-format t t) start)
                            "\n:END:\n")))
          (org-clock-hd-marker (copy-marker
                                (org-upwell-test--heading-marker journal)))
          (org-clock-start-time start))
     (cl-letf (((symbol-function 'org-clocking-p) (lambda () t)))
       (let ((segs (org-upwell-clock-segments 1)))
         (should (= 1 (length segs)))
         (should (equal "NEXT Live" (plist-get (car segs) :title))))))))

(ert-deftest org-upwell-test-clock-segments-are-clamped-to-the-window ()
  "A spell that started before the window starts at the window's edge."
  (org-upwell-test--with-dir
   (let* ((midnight (org-upwell--day-start 0))
          (before (time-subtract midnight 7200))
          (after (time-add midnight 3600)))
     (org-upwell-test--write-journal
      (concat "* NEXT Late\n:PROPERTIES:\n:ID: N1\n:END:\n:LOGBOOK:\nCLOCK: "
              (format-time-string (org-time-stamp-format t t) before) "--"
              (format-time-string (org-time-stamp-format t t) after)
              "\n:END:\n"))
     (let ((segs (org-upwell-clock-segments 1)))
       (should (= 1 (length segs)))
       (should-not (time-less-p (plist-get (car segs) :from) midnight))))))

;;;; Trace files

(ert-deftest org-upwell-test-read-traces-covers-every-day ()
  "The middle of a window is read, not only its ends."
  (org-upwell-test--with-dir
   (let* ((from (encode-time 0 0 9 3 9 2026))
          (to (encode-time 0 0 18 6 9 2026))
          (files (mapcar #'file-name-nondirectory
                         (org-upwell--trace-files-between from to))))
     (should (equal files
                    '("trace-2026-09-02.jsonl"
                      "trace-2026-09-03.jsonl"
                      "trace-2026-09-04.jsonl"
                      "trace-2026-09-05.jsonl"
                      "trace-2026-09-06.jsonl"))))))

;;;; Expand and the windows it was called from

(ert-deftest org-upwell-test-bench-does-not-take-its-own-window ()
  "C-c v on the bench must not replace the listing it just redrew."
  (org-upwell-test--with-dir
   (let* ((org-upwell-bench-open-max 0)
          (org-upwell-bench-open-location nil)
          (file (org-upwell-test--write-journal
                 "* NEXT Task\n:PROPERTIES:\n:ID: T1\n:END:\n"))
          (mk (org-upwell-test--heading-marker file)))
     (org-upwell--bench-draw (org-upwell-domain mk))
     (let ((bench (get-buffer-window "*org-upwell*" nil)))
       (should (window-live-p bench))
       (select-window bench)
       (org-upwell-bench)
       (should (window-live-p bench))
       (should (eq (window-buffer bench) (get-buffer "*org-upwell*")))))))

;;;; Opening

(ert-deftest org-upwell-test-bench-does-not-take-the-agenda-window ()
  "V in the agenda lays the row out.  The cursor goes to the listing --
asking for it is asking to read it -- and the agenda keeps its window: it
is a way of reading the heading, not somewhere to put the heading\='s file."
  (org-upwell-test--with-dir
   (let* ((org-upwell-bench-open-max 0)
          (org-upwell-bench-open-location nil)
          (file (org-upwell-test--write-journal
                 "* NEXT Task\n:PROPERTIES:\n:ID: T1\n:END:\n"))
          (mk (org-upwell-test--heading-marker file))
          (agenda (get-buffer-create "*Org Agenda*")))
     (with-current-buffer agenda (org-agenda-mode))
     (delete-other-windows)
     (set-window-buffer (selected-window) agenda)
     (let ((was (selected-window)))
       (org-upwell-bench mk)
       (should (eq (window-buffer (selected-window))
                   (get-buffer "*org-upwell*")))
       (should (window-live-p was))
       (should (eq (window-buffer was) agenda)))
     (kill-buffer agenda))))

(ert-deftest org-upwell-test-open-uses-org-upwell-open-function ()
  "The package's own knob, not a function name borrowed from a dotfile."
  (org-upwell-test--with-dir
   (let* ((p (expand-file-name "sheet.xlsx" dir))
          seen
          (org-upwell-open-function (lambda (path) (push path seen))))
     (write-region "x" nil p)
     (org-upwell-open (org-upwell-save (list :path p :name "sheet.xlsx")))
     (should (equal seen (list p))))))

;;;; Small mercies

(ert-deftest org-upwell-test-search-roots-skips-what-is-not-there ()
  "Roots are a setting, and a setting names machines this is not.

A directory that does not exist on this one is dropped rather than
walked, and a nil in the list must not reach `file-directory-p'."
  (org-upwell-test--with-dir
   (let ((org-upwell-search-roots (list dir "~/does-not-exist-org-upwell/" nil)))
     (should (equal (mapcar #'file-truename (org-upwell--search-roots))
                    (list (file-truename dir)))))))

(ert-deftest org-upwell-test-enable-dnd-is-idempotent ()
  "The bench redraws on every heading it follows."
  (with-temp-buffer
    (org-upwell-enable-dnd)
    (let ((once (length dnd-protocol-alist)))
      (org-upwell-enable-dnd)
      (org-upwell-enable-dnd)
      (should (= once (length dnd-protocol-alist)))
      (should (equal (seq-take dnd-protocol-alist 2)
                     org-upwell-dnd-handlers)))))

(ert-deftest org-upwell-test-pin-refuses-a-path-that-is-not-there ()
  "A record with no appearance can never be resolved, opened or cleared."
  (org-upwell-test--with-dir
   (cl-letf (((symbol-function 'org-upwell--current-heading-marker)
              (lambda () nil)))
     (should-error (org-upwell-pin (expand-file-name "gone.xlsx" dir))
                   :type 'user-error)
     (should-not (org-upwell-find :name "gone.xlsx")))))

(ert-deftest org-upwell-test-demo-off-without-on-keeps-the-agenda ()
  "Switching off a demo that never ran must not empty `org-agenda-files'."
  (org-upwell-test--with-dir
   (let* ((real (expand-file-name "real.org" dir))
          (org-agenda-files (list real))
          (org-upwell-demo--saved nil))
     (org-upwell-demo-mode -1)
     (should (equal org-agenda-files (list real))))))


;;;; What the background pass costs

(defun org-upwell-test--trace-day (dir n)
  "Write N traces for today under DIR and return the paths they name."
  (let ((now (floor (float-time))) paths)
    (dotimes (i n)
      (let ((path (expand-file-name (format "doc-%d.xlsx" i) dir)))
        (write-region "x" nil path)
        (org-upwell-test--write-trace (- now 3600 (- i)) path)
        (push path paths)))
    (nreverse paths)))

(ert-deftest org-upwell-test-one-pass-walks-the-store-once ()
  "The pass runs on a timer while somebody is working, so what it costs is
felt.  `org-upwell-save' asks whether an item is stored already, that asks up
to five times, and each ask used to walk the whole file -- so one trace walked
the store several times over and a day of them walked it hundreds of times."
  (org-upwell-test--with-dir
   (org-upwell-test--trace-day dir 20)
   (setq org-upwell--store-walks 0)
   (org-upwell-sync 1)
   (should (= 1 org-upwell--store-walks))))

(ert-deftest org-upwell-test-one-pass-writes-the-store-once ()
  "Saving after every record wrote the file once per trace."
  (org-upwell-test--with-dir
   (org-upwell-test--trace-day dir 20)
   (let ((writes 0)
         (orig (symbol-function 'save-buffer)))
     (cl-letf (((symbol-function 'save-buffer)
                (lambda (&rest a) (setq writes (1+ writes)) (apply orig a))))
       (org-upwell-sync 1))
     (should (<= writes 1)))))

(ert-deftest org-upwell-test-a-pass-that-changes-nothing-writes-nothing ()
  "The same traces come round again every time the timer fires.  Rewriting a
heading with the values it already holds costs a property edit apiece and
marks the file dirty, so the store went to disk once a minute for nothing."
  (org-upwell-test--with-dir
   (org-upwell-test--trace-day dir 20)
   (org-upwell-sync 1)
   (let ((writes 0)
         (orig (symbol-function 'save-buffer)))
     (cl-letf (((symbol-function 'save-buffer)
                (lambda (&rest a) (setq writes (1+ writes)) (apply orig a))))
       (org-upwell-sync 1))
     (should (= 0 writes)))))

(ert-deftest org-upwell-test-holding-the-store-changes-nothing-it-holds ()
  "Reading once instead of a hundred times has to give the same answer."
  (org-upwell-test--with-dir
   (let ((paths (org-upwell-test--trace-day dir 12)))
     (org-upwell-sync 1)
     (let ((held (sort (mapcar (lambda (m) (plist-get m :name))
                               (org-upwell-items))
                       #'string<)))
       ;; every trace is in the store, and once each
       (should (= (length paths) (length held)))
       (should (equal held (sort (mapcar #'file-name-nondirectory paths)
                                 #'string<)))
       ;; and a second pass with the store held open finds them all again
       (should (org-upwell-with-store
                 (seq-every-p (lambda (p) (org-upwell-find :path p)) paths)))))))

(ert-deftest org-upwell-test-the-pass-waits-for-a-quiet-moment ()
  "A repeating timer fires in the middle of a keystroke.  This pass reads the
whole store, so landing there is felt as the typing catching."
  (org-upwell-test--with-dir
   (let ((org-upwell-sync-interval 60)
         (org-upwell--sync-timer nil))
     (unwind-protect
         (progn
           (org-upwell-mode 1)
           (should (timerp org-upwell--sync-timer))
           (should (timer--idle-delay org-upwell--sync-timer)))
       (org-upwell-mode -1)))))

;;;; Directories

(ert-deftest org-upwell-test-basename-of-a-directory ()
  "A directory arrives with a separator on the end, and
`file-name-nondirectory' answers nothing at all for such a path."
  (should (equal (org-upwell-basename "/a/b/project/") "project"))
  (should (equal (org-upwell-basename "/a/b/c.txt") "c.txt"))
  (should (null (org-upwell-basename "/")))
  (should (null (org-upwell-basename nil))))

(ert-deftest org-upwell-test-a-directory-trace-is-named-after-the-directory ()
  "The watcher reports the window a person had open when nothing in it
was selected.  A nameless item is a blank line on the bench."
  (let ((tr (org-upwell--trace-from-alist
             (list (cons "ts" 1757000000)
                   (cons "app" "Finder")
                   (cons "title" "project")
                   (cons "path" "/Users/me/Documents/project/")
                   (cons "kind" "dir")))))
    (should (equal (plist-get tr :name) "project"))
    ;; the spec suggests it rather than deciding it, so the store takes it
    ;; only where it has no name of its own
    (should (equal (plist-get (org-upwell-trace-to-spec tr) :seen-as)
                   "project"))
    (should-not (plist-get (org-upwell-trace-to-spec tr) :name))))

(ert-deftest org-upwell-test-pinning-a-directory-names-it ()
  (org-upwell-test--with-dir
   (let ((directory (file-name-as-directory (expand-file-name "papers" dir))))
     (make-directory directory t)
     (should (equal (plist-get (org-upwell--spec-from-path directory) :name)
                    "papers")))))

(ert-deftest org-upwell-test-open-directory-reveals-the-file-that-is-there ()
  "Not the directory the path was stored with: a file filed away into a `done'
directory is resolved first, and the directory to stand in is the new one."
  (org-upwell-test--with-dir
   (let* ((a (expand-file-name "sheet.xlsx" dir))
          (sub (expand-file-name "done" dir))
          (b (expand-file-name "sheet.xlsx" sub))
          revealed)
     (write-region "x" nil a)
     (let ((m (org-upwell-save (list :path a :name "sheet.xlsx"))))
       (make-directory sub t)
       (rename-file a b)
       (let ((org-upwell-search-roots (list dir)))
         (cl-letf (((symbol-function 'org-upwell--reveal-external)
                    (lambda (path) (setq revealed path))))
           (org-upwell-open-directory (org-upwell-find :id (plist-get m :id))))))
     (should revealed)
     (should (equal (file-truename revealed) (file-truename b))))))

(ert-deftest org-upwell-test-open-directory-says-a-url-has-none ()
  (org-upwell-test--with-dir
   (let ((m (org-upwell-save (list :url "https://example.com/a"
                                   :name "a page"))))
     (should-error (org-upwell-open-directory m) :type 'user-error))))

(ert-deftest org-upwell-test-a-directory-trace-is-known-for-one ()
  "`kind' cannot answer alone: the Windows watcher calls the directory it
read a file, so the disk is asked as well."
  (org-upwell-test--with-dir
   (let ((directory (expand-file-name "papers" dir))
         (file (expand-file-name "papers/a.txt" dir)))
     (make-directory directory t)
     (write-region "x" nil file)
     (should (org-upwell-trace-directory-p (list :path directory :kind 'file)))
     (should (org-upwell-trace-directory-p (list :path "/gone/away/" :kind 'dir)))
     (should-not (org-upwell-trace-directory-p (list :path file :kind 'file))))))

(ert-deftest org-upwell-test-a-directory-walked-through-is-kept ()
  "It was dropped once, on the reasoning that the bench lists things to open
and the directory a file came from is already on the file's line.  That
reasoning holds only for somebody whose file manager is watched from
outside.  Where the work is kept is a thing to go to, and for anybody
working in dired it is the thing nothing else records."
  (org-upwell-test--with-dir
   (let* ((directory (expand-file-name "procurement" dir))
          (sheet (expand-file-name "procurement/quote.csv" dir))
          (file (org-upwell-test--write-journal
                 "* NEXT Task\n:PROPERTIES:\n:ID: T1\n:END:\n"))
          (mk (org-upwell-test--heading-marker file))
          (now (current-time)))
     (make-directory directory t)
     (write-region "x" nil sheet)
     (org-upwell-test--write-trace
      (floor (float-time (time-subtract now 1800))) directory)
     (org-upwell-test--write-trace
      (floor (float-time (time-subtract now 1500))) sheet)
     (org-upwell-claim-interval mk (time-subtract now 3600) now)
     (should (org-upwell-find :path sheet))
     (should (org-upwell-find :path directory))
     (should (org-upwell-directory-item-p (org-upwell-find :path directory)))
     (should (equal (list "procurement" "quote.csv")
                    (sort (mapcar (lambda (m) (plist-get m :name))
                                  (org-upwell-claimed-to "T1"))
                          #'string<))))))

(ert-deftest org-upwell-test-a-spell-of-only-directories-writes-an-id ()
  "`org-upwell-heading-id\=' creates an ID in the user's own file, so it is
asked for only when there is something to claim.  A spell that saw only
directories used to be nothing; now the directory is the claim."
  (org-upwell-test--with-dir
   (let* ((directory (expand-file-name "procurement" dir))
          (file (org-upwell-test--write-journal "* NEXT Task\n"))
          (mk (org-upwell-test--heading-marker file))
          (now (current-time)))
     (make-directory directory t)
     (org-upwell-test--write-trace
      (floor (float-time (time-subtract now 1800))) directory)
     (org-upwell-claim-interval mk (time-subtract now 3600) now)
     (should (org-with-point-at mk (org-id-get)))
     (should (org-upwell-find :path directory)))))

(ert-deftest org-upwell-test-a-spell-that-saw-nothing-writes-no-id ()
  "The guard that is still load-bearing: an ID in somebody's own file is
the only write this package makes there, and a spell with nothing in it
has no business leaving a mark."
  (org-upwell-test--with-dir
   (let* ((file (org-upwell-test--write-journal "* NEXT Task\n"))
          (mk (org-upwell-test--heading-marker file))
          (now (current-time)))
     (org-upwell-claim-interval mk (time-subtract now 3600) now)
     (should-not (org-with-point-at mk (org-id-get))))))

(ert-deftest org-upwell-test-sync-keeps-a-directory-seen-off-the-clock ()
  "Off the clock a trace becomes a record nothing holds, a row to deal with
later.  A directory is such a row like any other now."
  (org-upwell-test--with-dir
   (let ((directory (expand-file-name "procurement" dir)))
     (make-directory directory t)
     (org-upwell-test--write-trace (floor (float-time (current-time))) directory)
     (org-upwell-sync 1)
     (should (org-upwell-directory-item-p
              (org-upwell-find :path directory))))))

;;;; What the bench line says

(ert-deftest org-upwell-test-where-is-the-directory-not-the-name ()
  "The name is already the first thing on the line."
  (should (equal (org-upwell--item-where (list :path "/tmp/a/b/c.xlsx"))
                 "/tmp/a/b"))
  (should (equal (org-upwell--item-where
                  (list :url "https://contoso.sharepoint.com/sites/a/f.xlsx"))
                 "contoso.sharepoint.com"))
  (should (equal (org-upwell--item-where
                  (list :office "ms-excel:ofe|u|https://share.example/a/f.xlsx"))
                 "share.example")))

(ert-deftest org-upwell-test-a-directory-too-long-keeps-its-end ()
  "Cutting the end off leaves every deep path looking like every other.

Two copies of one file are in the same tree up to the last directory or
two, so the end is the whole of the answer."
  (let ((cut (org-upwell--tail "/home/me/Documents/project/2026/q3/meeting" 20)))
    (should (= 20 (string-width cut)))
    (should (string-suffix-p "q3/meeting" cut))
    (should-not (string-prefix-p "/home" cut))))

(ert-deftest org-upwell-test-ago-counts-in-the-right-unit ()
  (cl-flet ((ago (secs)
              (org-upwell--ago
               (list :opened (format-time-string "%Y-%m-%dT%H:%M:%S%z"
                                                 (time-subtract nil secs))))))
    (should (equal (ago (* 3 3600)) "3h"))
    (should (equal (ago (* 3 86400)) "3d"))
    (should (equal (ago (* 70 86400)) "2mo")))
  (should (equal (org-upwell--ago (list :name "never opened")) "")))

(ert-deftest org-upwell-test-bench-tells-two-of-the-same-name-apart ()
  "Two files called the same thing, kept in two directories.

A listing that shows only the name asks which one to open and gives
nothing to answer with."
  (org-upwell-test--with-dir
   (let* ((one (expand-file-name "a/quote.csv" dir))
          (two (expand-file-name "b/quote.csv" dir))
          (file (org-upwell-test--write-journal
                 "* NEXT Task\n:PROPERTIES:\n:ID: T1\n:END:\n"))
          (mk (org-upwell-test--heading-marker file)))
     (make-directory (file-name-directory one) t)
     (make-directory (file-name-directory two) t)
     (write-region "x" nil one)
     (write-region "x" nil two)
     (org-upwell-claim
      (org-upwell-save (list :path one :name "quote.csv" :provenance "pin"))
      "T1" 'confirmed)
     (org-upwell-claim
      (org-upwell-save (list :path two :name "quote.csv" :provenance "drop"))
      "T1" 'confirmed)
     (org-upwell--bench-draw (org-upwell-domain mk))
     (with-current-buffer "*org-upwell*"
       (let ((text (buffer-string)))
         (should (= 2 (cl-count-if (lambda (l) (string-match-p "quote\\.csv" l))
                                   (split-string text "\n"))))
         (should (string-match-p "/a +pin" text))
         (should (string-match-p "/b +drop" text)))))))

(ert-deftest org-upwell-test-the-directory-column-is-only-as-wide-as-it-needs ()
  "On a wide frame, a column padded to the width left over puts a hand's
width of blank between two short columns."
  (let ((short (list (list :path "/a/b/x.txt")))
        (long (list (list :path (concat "/" (make-string 90 ?d) "/x.txt")))))
    (should (= 12 (cdr (org-upwell--bench-widths short (current-buffer)))))
    (should (< 12 (cdr (org-upwell--bench-widths long (current-buffer)))))))

(ert-deftest org-upwell-test-a-title-loses-the-window-and-keeps-the-page ()
  "A browser writes its own name on every window it owns, and on Windows the
watcher can read nothing finer than the window.  The same handful of
characters then arrives on every URL alike."
  (should (equal (org-upwell--strip-title-noise
                  "納品スケジュールの調整 - Profile 1 - Microsoft Edge")
                 "納品スケジュールの調整"))
  (should (equal (org-upwell--strip-title-noise "Some page - Google Chrome")
                 "Some page"))
  (should (equal (org-upwell--strip-title-noise "Some page — Mozilla Firefox")
                 "Some page"))
  ;; and a page that is about one keeps its subject
  (should (equal (org-upwell--strip-title-noise "菌根 - Wikipedia")
                 "菌根 - Wikipedia"))
  (should (equal (org-upwell--strip-title-noise
                  "Microsoft Edge のリリースノート - Microsoft Edge")
                 "Microsoft Edge のリリースノート")))

(ert-deftest org-upwell-test-a-named-profile-is-left-alone ()
  "Nothing tells a profile somebody named apart from the last part of a
title, so a rule that took two segments would quietly eat the subject of
every page whose title ends in a phrase."
  (should (equal (org-upwell--strip-title-noise "会議資料 - 共有 - Microsoft Edge")
                 "会議資料 - 共有")))

(ert-deftest org-upwell-test-a-name-keeps-its-beginning ()
  "A name says what the thing is in its first word.  Cut from the same end as
a directory, every row that came out of one browser read the same three words."
  (org-upwell-test--with-dir
    (let* ((file (org-upwell-test--write-journal
                  "* NEXT Task\n:PROPERTIES:\n:ID: T1\n:END:\n"))
           (mk (org-upwell-test--heading-marker file)))
      (dolist (pair '(("納品スケジュールの調整について先方と詰める"
                       "https://example.com/a")
                      ("見積書の差し替えについて先方と詰める"
                       "https://example.com/b")))
        (org-upwell-claim
         (org-upwell-save (list :url (cadr pair) :name (car pair)
                                :provenance "trace"))
         "T1" 'confirmed))
      (org-upwell--bench-draw (org-upwell-domain mk))
      (with-current-buffer "*org-upwell*"
        (let ((text (buffer-string)))
          (should (string-match-p "納品スケジュール" text))
          (should (string-match-p "見積書の差し替え" text)))))))

(ert-deftest org-upwell-test-a-host-is-cut-from-the-other-end ()
  "A directory is told apart by its last name and a host by its first, so the
two are cut from opposite ends.  Cut alike, every site behind one tenant
reads as the same dozen characters."
  (org-upwell-test--with-dir
    (let ((one (list :url "https://contoso.sharepoint.com/sites/a/x.aspx"
                     :name "x"))
          (two (list :url "https://fabrikam.sharepoint.com/sites/a/x.aspx"
                     :name "x"))
          (dir (list :path "/var/tmp/deep/tree/procurement/quote.csv"
                     :name "quote.csv")))
      (should-not (equal (org-upwell--fit-where one 14)
                         (org-upwell--fit-where two 14)))
      (should (string-prefix-p "contoso" (org-upwell--fit-where one 14)))
      ;; and the directory still keeps its end
      (should (string-suffix-p "procurement" (org-upwell--fit-where dir 14))))))

(ert-deftest org-upwell-test-the-bench-keys-are-announced ()
  "Eldoc keeps an obarray of the commands it will speak after and says
nothing after anything else.  Motion was in it and the bench\='s own keys were
not, so the line was announced when `n' moved to it and silent when `m' did
-- and `m' marks and moves down, so the line it lands on is exactly the one
somebody is about to act on."
  (dolist (command '("org-upwell-bench-toggle-mark"
                     "org-upwell-bench-unmark"
                     "org-upwell-bench-drop"
                     "org-upwell-bench"))
    (should (intern-soft command eldoc-message-commands))))

(ert-deftest org-upwell-test-marking-says-where-it-landed ()
  "And what it says is the line it moved to, not the one it marked."
  (org-upwell-test--with-dir
    (let* ((file (org-upwell-test--write-journal
                  "* NEXT Task\n:PROPERTIES:\n:ID: T1\n:END:\n"))
           (mk (org-upwell-test--heading-marker file)))
      (dolist (name '("alpha.txt" "beta.txt"))
        (let ((p (expand-file-name name dir)))
          (write-region "x" nil p)
          (org-upwell-claim
           (org-upwell-save (list :path p :name name :provenance "pin"))
           "T1" 'confirmed)))
      (org-upwell--bench-draw (org-upwell-domain mk))
      (with-current-buffer "*org-upwell*"
        (goto-char (point-min))
        (should (search-forward "alpha.txt" nil t))
        (beginning-of-line)
        (org-upwell-bench-toggle-mark)
        ;; marked alpha, moved to beta, and says beta
        (should (string-match-p "beta\\.txt" (org-upwell-bench-eldoc-function)))))))

(ert-deftest org-upwell-test-the-echo-area-says-the-whole-of-it ()
  "The two things a column had to shorten, where a glance already goes."
  (org-upwell-test--with-dir
    (let* ((file (org-upwell-test--write-journal
                  "* NEXT Task\n:PROPERTIES:\n:ID: T1\n:END:\n"))
           (mk (org-upwell-test--heading-marker file))
           (name "納品スケジュールの調整について先方と詰める")
           (url "https://contoso.sharepoint.com/sites/sales/schedule.aspx"))
      (org-upwell-claim
       (org-upwell-save (list :url url :name name :provenance "trace"))
       "T1" 'confirmed)
      (org-upwell--bench-draw (org-upwell-domain mk))
      (with-current-buffer "*org-upwell*"
        (goto-char (point-min))
        (should (search-forward "納品" nil t))
        (beginning-of-line)
        (let ((said (org-upwell-bench-eldoc-function)))
          (should said)
          (should (string-match-p (regexp-quote name) said))
          (should (string-match-p (regexp-quote url) said)))))))

;;;; Clock-out

(ert-deftest org-upwell-test-clock-out-shows-the-bench-and-asks-nothing ()
  "One spell touches several files, and a question naming none of them
can only be answered by saying yes."
  (org-upwell-test--with-dir
   (let* ((org-upwell-review-on-clock-out 'bench)
          (p (expand-file-name "doc.xlsx" dir))
          (file (org-upwell-test--write-journal
                 "* NEXT Task\n:PROPERTIES:\n:ID: T1\n:END:\n"))
          (mk (org-upwell-test--heading-marker file))
          (now (current-time))
          (from (time-subtract now 3600)))
     (write-region "x" nil p)
     (org-upwell-test--write-trace (floor (float-time (time-subtract now 1800))) p)
     (cl-letf (((symbol-function 'read-char-choice)
                (lambda (&rest _) (error "org-upwell asked at clock-out"))))
       (should (org-upwell-review-interval mk from now)))
     (should (get-buffer-window "*org-upwell*" nil))
     (should (eq 'provisional
                 (org-upwell-claim-status
                  (plist-get (org-upwell-find :path p) :claims) "T1"))))))

(ert-deftest org-upwell-test-the-question-names-the-files ()
  "`ask' is not the default any more, but it is still asked of a person."
  (org-upwell-test--with-dir
   (let* ((org-upwell-review-on-clock-out 'ask)
          (p (expand-file-name "doc.xlsx" dir))
          (file (org-upwell-test--write-journal
                 "* NEXT Task\n:PROPERTIES:\n:ID: T1\n:END:\n"))
          (mk (org-upwell-test--heading-marker file))
          (now (current-time))
          (from (time-subtract now 3600))
          prompt)
     (write-region "x" nil p)
     (org-upwell-test--write-trace (floor (float-time (time-subtract now 1800))) p)
     (cl-letf (((symbol-function 'read-char-choice)
                (lambda (p &rest _) (setq prompt p) ?\r)))
       (org-upwell-review-interval mk from now))
     (should prompt)
     (should (string-match-p "doc\\.xlsx" prompt)))))

;;;; Which heading the agenda row is

(ert-deftest org-upwell-test-agenda-row-with-only-org-marker ()
  "A row from a custom block carries `org-marker' and no `org-hd-marker'.

Reading one of the two made V in such an agenda fall through to a
completing-read of every heading, which looks like a different command."
  (org-upwell-test--with-dir
   (let* ((file (org-upwell-test--write-journal
                 "* NEXT Task\n:PROPERTIES:\n:ID: T1\n:END:\n"))
          (mk (org-upwell-test--heading-marker file))
          (agenda (get-buffer-create "*Org Agenda*")))
     (unwind-protect
         (with-current-buffer agenda
           (org-agenda-mode)
           (let ((inhibit-read-only t))
             (erase-buffer)
             (insert (propertize "  Task\n" 'org-marker mk)))
           (goto-char (point-min))
           (should (equal mk (org-upwell--current-heading-marker))))
       (kill-buffer agenda)))))

(ert-deftest org-upwell-test-bench-with-a-prefix-asks-anyway ()
  "C-u C-c v is the way to the list when point is on a heading."
  (org-upwell-test--with-dir
   (let* ((org-upwell-bench-open-max 0)
          (org-upwell-bench-open-location nil)
          (file (org-upwell-test--write-journal
                 "* NEXT Task\n:PROPERTIES:\n:ID: T1\n:END:\n"))
          (mk (org-upwell-test--heading-marker file))
          (asked 0))
     (cl-letf (((symbol-function 'org-upwell--read-heading-marker)
                (lambda () (setq asked (1+ asked)) mk)))
       (with-current-buffer (marker-buffer mk)
         (goto-char mk)
         (let ((current-prefix-arg '(4)))
           (call-interactively #'org-upwell-bench))
         (should (= 1 asked))
         (let ((current-prefix-arg nil))
           (call-interactively #'org-upwell-bench))
         (should (= 1 asked)))))))

;;;; Keeping and dropping from the bench

(ert-deftest org-upwell-test-bench-drop-has-the-no-stay-said ()
  "The intersection runs again on a timer.  A claim merely forgotten
comes back on the next pass, so dropping has to be written down."
  (org-upwell-test--with-dir
   (let* ((p (expand-file-name "doc.xlsx" dir))
          (file (org-upwell-test--write-journal
                 "* NEXT Task\n:PROPERTIES:\n:ID: T1\n:END:\n"))
          (mk (org-upwell-test--heading-marker file)))
     (write-region "x" nil p)
     (org-upwell-claim
      (org-upwell-save (list :path p :name "doc.xlsx" :provenance "trace"))
      "T1" 'provisional)
     (org-upwell--bench-draw (org-upwell-domain mk))
     (with-current-buffer "*org-upwell*"
       (goto-char (point-min))
       (should (search-forward "doc.xlsx" nil t))
       (beginning-of-line)
       (org-upwell-bench-drop)
       (should-not (plist-get org-upwell-bench-domain :items)))
     (should (eq 'rejected
                 (org-upwell-claim-status
                  (plist-get (org-upwell-find :path p) :claims) "T1"))))))

(ert-deftest org-upwell-test-bench-keep-confirms ()
  (org-upwell-test--with-dir
   (let* ((p (expand-file-name "doc.xlsx" dir))
          (file (org-upwell-test--write-journal
                 "* NEXT Task\n:PROPERTIES:\n:ID: T1\n:END:\n"))
          (mk (org-upwell-test--heading-marker file)))
     (write-region "x" nil p)
     (org-upwell-claim
      (org-upwell-save (list :path p :name "doc.xlsx" :provenance "trace"))
      "T1" 'provisional)
     (org-upwell--bench-draw (org-upwell-domain mk))
     (with-current-buffer "*org-upwell*"
       (goto-char (point-min))
       (should (search-forward "doc.xlsx" nil t))
       (beginning-of-line)
       (org-upwell-bench-keep))
     (should (eq 'confirmed
                 (org-upwell-claim-status
                  (plist-get (org-upwell-find :path p) :claims) "T1"))))))

(ert-deftest org-upwell-test-purging-sweeps-the-noes-that-outlived-their-use ()
  "A no is written down so the next pass of the intersection does not mint
the same thing again.  It stops being worth keeping once nothing has
sighted the thing for a month -- and then it is bookkeeping, which is what
this sweeps.  Nothing else goes: a record with claims on it is work."
  (org-upwell-test--with-dir
    (let ((old (expand-file-name "old.xlsx" dir))
          (recent (expand-file-name "recent.xlsx" dir))
          (held (expand-file-name "held.xlsx" dir)))
      (dolist (p (list old recent held)) (write-region "x" nil p))
      (org-upwell-save (list :path old :name "old.xlsx"))
      (org-upwell-save (list :path recent :name "recent.xlsx"))
      (org-upwell-claim (org-upwell-save (list :path held :name "held.xlsx"))
                        "T1" 'confirmed)
      (org-upwell-forget (org-upwell-find :path old))
      (org-upwell-forget (org-upwell-find :path recent))
      ;; age the first no by two months
      (org-upwell-save
       (plist-put (copy-sequence (org-upwell-find :path old))
                  :forgotten (format-time-string
                              "%Y-%m-%dT%H:%M:%S%z"
                              (time-subtract (current-time)
                                             (days-to-time 60)))))
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
        (should (= 1 (org-upwell-purge 30))))
      (should-not (org-upwell-find :path old))
      ;; the young no stays, and so does the record somebody holds
      (should (org-upwell-forgotten-p (org-upwell-find :path recent)))
      (should (org-upwell-find :path held))
      ;; and a thing whose no was swept comes back on the next sighting,
      ;; with a record of its own: that is a new sighting, not the old one
      (org-upwell-save (list :seen-as "old" :path old :provenance "trace"))
      (should (org-upwell-find :path old))
      (should-not (org-upwell-forgotten-p (org-upwell-find :path old))))))

(ert-deftest org-upwell-test-purging-asks-and-takes-no-for-an-answer ()
  "It erases records, which nothing else here does.  A count in a question
is the whole warning."
  (org-upwell-test--with-dir
    (let ((p (expand-file-name "old.xlsx" dir)))
      (write-region "x" nil p)
      (org-upwell-save (list :path p :name "old.xlsx"))
      (org-upwell-forget (org-upwell-find :path p))
      (org-upwell-save
       (plist-put (copy-sequence (org-upwell-find :path p))
                  :forgotten (format-time-string
                              "%Y-%m-%dT%H:%M:%S%z"
                              (time-subtract (current-time)
                                             (days-to-time 60)))))
      (let (asked)
        (cl-letf (((symbol-function 'yes-or-no-p)
                   (lambda (q &rest _) (setq asked q) nil)))
          (should (= 0 (org-upwell-purge 30))))
        (should (string-match-p "1 forgotten record" (or asked "")))
        (should (org-upwell-find :path p)))
      ;; and with nothing old enough it says so rather than asking
      (cl-letf (((symbol-function 'yes-or-no-p)
                 (lambda (&rest _) (error "asked with nothing to erase"))))
        (should (= 0 (org-upwell-purge 3650)))))))

(ert-deftest org-upwell-test-forgetting-survives-the-next-pass ()
  "The trace log still holds the sighting that minted it, and the
intersection runs every minute -- so a record deleted at three o'clock was
minted again four minutes later and the key looked broken.  The no is
written down, for the same reason a rejection is."
  (org-upwell-test--with-dir
    (let* ((p (expand-file-name "doc.xlsx" dir))
           (spec (list :seen-as "doc - Excel" :path p :provenance "trace")))
      (write-region "x" nil p)
      (org-upwell-save spec)
      (org-upwell-forget (org-upwell-find :path p))
      ;; the watcher saw it again a minute later
      (org-upwell-save spec)
      (should (org-upwell-forgotten-p (org-upwell-find :path p)))
      (should-not (seq-find (lambda (m) (equal (plist-get m :path) p))
                            (org-upwell-live-items)))
      ;; nor does the clock bring it back: a provisional claim is the
      ;; watcher speaking, and it was the watcher that got it forgotten
      (org-upwell-claim (org-upwell-find :path p) "T1" 'provisional)
      (should (org-upwell-forgotten-p (org-upwell-find :path p)))
      ;; a person's yes does, because it outranks their earlier no -- and
      ;; pinning is how that is said from the keyboard, since a forgotten
      ;; thing is on no listing to press a key on
      (let ((file (org-upwell-test--write-journal
                   "* NEXT Task\n:PROPERTIES:\n:ID: T1\n:END:\n")))
        (cl-letf (((symbol-function 'org-upwell--current-heading-marker)
                   (lambda () (org-upwell-test--heading-marker file))))
          (org-upwell-pin p)))
      (should-not (org-upwell-forgotten-p (org-upwell-find :path p)))
      (should (seq-find (lambda (m) (equal (plist-get m :path) p))
                        (org-upwell-live-items))))))

(ert-deftest org-upwell-test-a-name-somebody-chose-outlives-the-watcher ()
  "What a window was called is a sighting; a name in the store was a
decision.  Tidying one used to last until the next pass of the
intersection put the browser's own words back."
  (org-upwell-test--with-dir
    (let* ((p (expand-file-name "quote - Excel.xlsx" dir))
           (spec (list :seen-as "quote - Excel" :path p :provenance "trace")))
      (write-region "x" nil p)
      (org-upwell-save spec)
      (should (equal "quote - Excel" (plist-get (org-upwell-find :path p) :name)))
      ;; somebody tidies it
      (org-upwell-save (plist-put (copy-sequence (org-upwell-find :path p))
                                  :name "quote"))
      ;; and the watcher goes on seeing the window it was called in
      (org-upwell-save spec)
      (should (equal "quote" (plist-get (org-upwell-find :path p) :name))))))

(ert-deftest org-upwell-test-how-it-came-to-be-known-is-its-first-answer ()
  "A file somebody pinned does not become a trace because the watcher
noticed it afterwards, any more than it was captured twice."
  (org-upwell-test--with-dir
    (let ((p (expand-file-name "doc.xlsx" dir)))
      (write-region "x" nil p)
      (org-upwell-save (list :path p :name "doc.xlsx" :provenance "pin"))
      (org-upwell-save (list :path p :seen-as "doc - Excel" :provenance "trace"))
      (should (equal "pin" (plist-get (org-upwell-find :path p) :provenance))))))

(ert-deftest org-upwell-test-bench-forget-takes-it-off-every-listing ()
  "Dropping keeps the record and says it is not this heading's.  Forgetting
says it was not worth recording at all, and nothing lists it again."
  (org-upwell-test--with-dir
   (let* ((p (expand-file-name "doc.xlsx" dir))
          (other (expand-file-name "keep.xlsx" dir))
          (file (org-upwell-test--write-journal
                 "* NEXT Task\n:PROPERTIES:\n:ID: T1\n:END:\n"))
          (mk (org-upwell-test--heading-marker file)))
     (write-region "x" nil p)
     (write-region "x" nil other)
     (org-upwell-claim
      (org-upwell-save (list :path p :name "doc.xlsx" :provenance "trace"))
      "T1" 'confirmed)
     (org-upwell-claim
      (org-upwell-save (list :path other :name "keep.xlsx" :provenance "pin"))
      "T1" 'confirmed)
     (org-upwell--bench-draw (org-upwell-domain mk))
     (with-current-buffer "*org-upwell*"
       (goto-char (point-min))
       (should (search-forward "doc.xlsx" nil t))
       (beginning-of-line)
       (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
         (org-upwell-bench-forget)))
     ;; gone from what anybody reads
     (should-not (seq-find (lambda (m) (equal (plist-get m :path) p))
                           (org-upwell-live-items)))
     (should (seq-find (lambda (m) (equal (plist-get m :path) other))
                       (org-upwell-live-items)))
     ;; and the no is written down, which is what makes it stick
     (should (org-upwell-forgotten-p (org-upwell-find :path p)))
     (should-not (plist-get (org-upwell-find :path p) :claims)))))

;;;; The window the file lands in

(ert-deftest org-upwell-test-nothing-above-a-bench-that-is-not-showing ()
  "With no strip on the frame, this action function has no opinion."
  (org-upwell-test--with-dir
   (should-not (org-upwell-display-above-bench (current-buffer) nil))))

(ert-deftest org-upwell-test-the-file-reuses-the-window-above-the-bench ()
  "The pane that was reading the entry keeps reading it; no new window."
  (org-upwell-test--with-dir
   (let* ((file (org-upwell-test--write-journal
                 "* NEXT Task\n:PROPERTIES:\n:ID: T1\n:END:\n"))
          (mk (org-upwell-test--heading-marker file)))
     (delete-other-windows)
     (set-window-buffer (selected-window) (marker-buffer mk))
     (org-upwell--bench-draw (org-upwell-domain mk))
     (let* ((bench (get-buffer-window "*org-upwell*" nil))
            (above (window-in-direction 'above bench))
            (n (length (window-list nil 'nomini)))
            (win (org-upwell-display-above-bench (marker-buffer mk) nil)))
       (should (eq win above))
       (should (= n (length (window-list nil 'nomini))))))))

(ert-deftest org-upwell-test-the-agenda-is-not-where-the-file-goes ()
  "C-i from the agenda must not put the file in the agenda's window, and
must not put it in the strip either.  It is cut in between."
  (org-upwell-test--with-dir
   (let* ((file (org-upwell-test--write-journal
                 "* NEXT Task\n:PROPERTIES:\n:ID: T1\n:END:\n"))
          (mk (org-upwell-test--heading-marker file))
          (agenda (get-buffer-create "*Org Agenda*")))
     (unwind-protect
         (progn
           (with-current-buffer agenda (org-agenda-mode))
           (delete-other-windows)
           (set-window-buffer (selected-window) agenda)
           (org-upwell--bench-draw (org-upwell-domain mk))
           (let* ((bench (get-buffer-window "*org-upwell*" nil))
                  (win (org-upwell-display-above-bench (marker-buffer mk) nil)))
             (should (window-live-p win))
             (should-not (eq win bench))
             (should (eq bench (window-in-direction 'below win)))
             (should (eq (window-buffer win) (marker-buffer mk)))
             (should (get-buffer-window agenda nil))))
       (kill-buffer agenda)))))

(ert-deftest org-upwell-test-bench-follows-the-agenda-on-its-own ()
  "Org's own follow opens the entry's file in another window, which is the
movement this setting exists to do without.  Under
`org-upwell-follow-mode', which says whether this package draws by itself
at all."
  (org-upwell-test--with-dir
   (let* ((file (org-upwell-test--write-journal
                 "* NEXT Task\n:PROPERTIES:\n:ID: T1\n:END:\n"))
          (mk (org-upwell-test--heading-marker file))
          (org-upwell-follow-mode t)
          (org-upwell-agenda-follow t)
          (org-agenda-follow-mode nil)
          (org-upwell-follow-delay nil)
          (agenda (get-buffer-create "*Org Agenda*"))
          drawn)
     (unwind-protect
         (with-current-buffer agenda
           (org-agenda-mode)
           (let ((inhibit-read-only t))
             (erase-buffer)
             (insert (propertize "  Task\n" 'org-hd-marker mk)))
           (goto-char (point-min))
           (cl-letf (((symbol-function 'org-upwell--follow-draw)
                      (lambda (m) (setq drawn m))))
             (org-upwell--agenda-follow))
           (should (equal drawn mk)))
       (kill-buffer agenda)))))

(ert-deftest org-upwell-test-off-means-off-in-the-agenda-too ()
  "One switch for whether this package draws by itself.  The two ways in
were gated separately, so turning the mode off stopped the Org buffers and
left the agenda drawing with nothing to stop it.

And Org\'s own follow does not turn this one on: a switch belonging to Org
decides what Org does.  Both may be on, and then both happen."
  (org-upwell-test--with-dir
   (let* ((file (org-upwell-test--write-journal
                 "* NEXT Task\n:PROPERTIES:\n:ID: T1\n:END:\n"))
          (mk (org-upwell-test--heading-marker file))
          (org-upwell-follow-delay nil)
          (agenda (get-buffer-create "*Org Agenda*"))
          drawn)
     (unwind-protect
         (with-current-buffer agenda
           (org-agenda-mode)
           (let ((inhibit-read-only t))
             (erase-buffer)
             (insert (propertize "  Task\n" 'org-hd-marker mk)))
           (goto-char (point-min))
           (cl-letf (((symbol-function 'org-upwell--follow-draw)
                      (lambda (m) (setq drawn m))))
             ;; the mode off: nothing, however the rest is set
             (let ((org-upwell-follow-mode nil)
                   (org-upwell-agenda-follow t)
                   (org-agenda-follow-mode t))
               (org-upwell--agenda-follow)
               (should-not drawn))
             ;; the mode on, but not following in the agenda: still nothing
             (let ((org-upwell-follow-mode t)
                   (org-upwell-agenda-follow nil)
                   (org-agenda-follow-mode t))
               (org-upwell--agenda-follow)
               (should-not drawn))
             ;; both of ours: drawn, and Org\'s own switch was never needed
             (let ((org-upwell-follow-mode t)
                   (org-upwell-agenda-follow t)
                   (org-agenda-follow-mode nil))
               (org-upwell--agenda-follow)
               (should (equal drawn mk)))))
       (kill-buffer agenda)))))

(defun org-upwell-test--dir-tree (dir)
  "Write a project carrying DIR and a child that inherits it.  Return the file."
  (org-upwell-test--write-journal
   (concat "* NEXT Project\n:PROPERTIES:\n:ID: P\n:UPWELL_DIR: " dir
           "\n:END:\n** NEXT Child task\n:PROPERTIES:\n:ID: C\n:END:\n")))

(ert-deftest org-upwell-test-where-the-work-is-done-is-in-the-header ()
  "In the header rather than among the rows.  Every row is a record and
every row command expects one, so a row for a directory nothing stored would
look like the others and answer to half their keys."
  (org-upwell-test--with-dir
    (let* ((work (expand-file-name "acme/" (file-name-directory (org-upwell-file))))
           (file (org-upwell-test--dir-tree work)))
      (make-directory work t)
      (org-upwell-bench (org-upwell-test--marker-at-id file "P"))
      (with-current-buffer "*org-upwell*"
        (let* ((lines (split-string (substring-no-properties (buffer-string)) "\n"))
               (header (nth 1 lines)))
          ;; the second line, under the title, before any section
          (should (string-match-p "work here" header))
          (should (string-match-p "acme" header))
          (should (string-match-p "main" header))
          ;; quoted: `?' is a quantifier, and "main?" as a regexp matches "main"
          (should-not (string-match-p (regexp-quote "main?") header)))))))

(ert-deftest org-upwell-test-the-header-line-is-a-button-end-to-end ()
  "`j\=' and `k\=' hold point at the beginning of the line, and a button that
started three words in was a button RET never landed on."
  (org-upwell-test--with-dir
    (let* ((work (expand-file-name "acme/" (file-name-directory
                                            (org-upwell-file))))
           (file (org-upwell-test--dir-tree work))
           visited)
      (make-directory work t)
      (org-upwell-bench (org-upwell-test--marker-at-id file "P"))
      (with-current-buffer "*org-upwell*"
        (goto-char (point-min))
        (should (re-search-forward "work here" nil t))
        (beginning-of-line)                ; where j and k leave the cursor
        (should (button-at (point)))
        (should (org-upwell--place-at-point))
        (cl-letf (((symbol-function 'org-upwell--open-path-emacs)
                   (lambda (p) (setq visited p))))
          (org-upwell-bench-open-at-point))
        (should (equal (directory-file-name work)
                       (directory-file-name visited)))))))

(ert-deftest org-upwell-test-the-header-keeps-the-end-of-the-path ()
  "The line truncates at the window edge, and what tells two directories
apart is their last name -- the same reason a row cuts its directory from
the beginning."
  (org-upwell-test--with-dir
    (let* ((deep (expand-file-name
                  (concat "a-very-long-directory-name-indeed/"
                          "another-long-one-to-push-it-along/"
                          "and-a-third-for-good-measure/acme/")
                  dir))
           (file (org-upwell-test--dir-tree deep)))
      (make-directory deep t)
      (org-upwell--bench-draw (org-upwell-domain
                               (org-upwell-test--marker-at-id file "P")))
      (with-current-buffer "*org-upwell*"
        (let ((line (car (seq-filter
                          (lambda (l) (string-match-p "work here" l))
                          (split-string (substring-no-properties
                                         (buffer-string))
                                        "\n")))))
          (should line)
          (should (<= (string-width line) (org-upwell--bench-width)))
          ;; the end survives, the beginning is what went
          (should (string-match-p "acme" line))
          (should (string-match-p "…" line)))))))

(ert-deftest org-upwell-test-the-place-in-the-header-can-be-opened ()
  "The header names the directory the heading's work is done in, and both
opening keys were dead on that line: the listing named a place and then had
to be left in order to go to it.  Not a row -- the row commands all want a
stored item -- so RET falls through to the button and `^\=' reads the place."
  (org-upwell-test--with-dir
    (let* ((work (expand-file-name "acme/" (file-name-directory
                                            (org-upwell-file))))
           (file (org-upwell-test--dir-tree work))
           visited revealed)
      (make-directory work t)
      (org-upwell-bench (org-upwell-test--marker-at-id file "P"))
      (with-current-buffer "*org-upwell*"
        (goto-char (point-min))
        (should (re-search-forward "acme" nil t))
        (goto-char (match-beginning 0))
        ;; no item here: the header is not a row, and must not become one
        (should-not (org-upwell--bench-item-at-point))
        (cl-letf (((symbol-function 'org-upwell--open-path-emacs)
                   (lambda (p) (setq visited p)))
                  ((symbol-function 'org-upwell--reveal-external)
                   (lambda (p) (setq revealed p))))
          (org-upwell-bench-open-at-point)
          (should (equal (directory-file-name work)
                         (directory-file-name visited)))
          (org-upwell-open-directory)
          (should (equal (directory-file-name work) revealed)))))))

(ert-deftest org-upwell-test-the-work-directory-is-one-key-away ()
  "The place the work is done is the row somebody goes to over and over.
Putting the cursor on the header line first is a step, and a step is what
makes a key not worth pressing."
  (org-upwell-test--with-dir
    (let* ((work (expand-file-name "acme/" (file-name-directory
                                            (org-upwell-file))))
           (file (org-upwell-test--dir-tree work))
           visited)
      (make-directory work t)
      (org-upwell-bench (org-upwell-test--marker-at-id file "P"))
      (with-current-buffer "*org-upwell*"
        (goto-char (point-max))          ; the foot: not the header line
        (cl-letf (((symbol-function 'org-upwell--open-path-emacs)
                   (lambda (p) (setq visited p))))
          (org-upwell-work-directory))
        (should (equal (directory-file-name work)
                       (directory-file-name visited))))
      (should (eq (lookup-key org-upwell-bench-mode-map (kbd "w"))
                  #'org-upwell-work-directory))
      ;; the old name still answers, for a configuration that binds it
      (should (eq (indirect-function 'org-upwell-work-here)
                  (indirect-function 'org-upwell-work-directory))))))

(ert-deftest org-upwell-test-with-nothing-said-it-asks-where ()
  "\"Take me to the work\" cannot answer nothing where nobody has ever said
where the work is.  It asks, writes the answer down, and goes -- and never
writes the guess: a download directory promoted to a project's home by a
keystroke nobody read is the failure this avoids."
  (org-upwell-test--with-dir
    (let* ((work (expand-file-name "acme/" dir))
           (file (org-upwell-test--write-journal
                  "* NEXT Task\n:PROPERTIES:\n:ID: T1\n:END:\n"))
           (mk (org-upwell-test--marker-at-id file "T1"))
           asked visited)
      (make-directory work t)
      ;; Something to guess from, and somewhere else than the answer: the
      ;; guess must not be what gets written.
      (let ((elsewhere (expand-file-name "downloads/" dir)))
        (make-directory elsewhere t)
        (write-region "x" nil (expand-file-name "quote.xlsx" elsewhere))
        (org-upwell-claim
         (org-upwell-save (list :path (expand-file-name "quote.xlsx" elsewhere)))
         "T1" 'confirmed))
      (org-upwell-bench mk)
      (should (eq 'guessed (cdr (org-upwell-working-directory
                                 (org-upwell-domain mk)))))
      (with-current-buffer "*org-upwell*"
        (cl-letf (((symbol-function 'read-directory-name)
                   (lambda (prompt &rest _) (setq asked prompt) work))
                  ((symbol-function 'org-upwell--open-path-emacs)
                   (lambda (p) (setq visited p))))
          (org-upwell-work-directory)))
      (should (string-match-p "Task" (or asked "")))
      (should (equal (directory-file-name work)
                     (directory-file-name visited)))
      (should (equal (cons (directory-file-name work) 'marked)
                     (org-upwell-working-directory (org-upwell-domain mk)))))))

(ert-deftest org-upwell-test-an-inherited-directory-says-where-it-came-from ()
  "`org-entry-get' with inheritance returns the value and not where it came
from, and a directory nobody set on this heading is one they cannot account
for."
  (org-upwell-test--with-dir
    (let* ((work (expand-file-name "acme/" (file-name-directory (org-upwell-file))))
           (file (org-upwell-test--dir-tree work)))
      (make-directory work t)
      (org-upwell-bench (org-upwell-test--marker-at-id file "C"))
      (with-current-buffer "*org-upwell*"
        (let ((header (nth 1 (split-string (substring-no-properties (buffer-string))
                                           "\n"))))
          (should (string-match-p "acme" header))
          (should (string-match-p "NEXT Project" header))))
      ;; and on the heading that carries it, there is nobody to name
      (org-upwell-bench (org-upwell-test--marker-at-id file "P"))
      (with-current-buffer "*org-upwell*"
        (let ((header (nth 1 (split-string (substring-no-properties (buffer-string))
                                           "\n"))))
          (should-not (string-match-p "from" header)))))))

(ert-deftest org-upwell-test-a-guess-says-that-it-is-one ()
  "Guessed from where the files are, which is a count: a heading whose
downloads have piled up answers with the download directory.  So which way
the answer came is part of the answer."
  (org-upwell-test--with-dir
    (let* ((dir (file-name-directory (org-upwell-file)))
           (work (expand-file-name "downloads/" dir))
           (file (org-upwell-test--write-journal
                  "* NEXT Task\n:PROPERTIES:\n:ID: T\n:END:\n")))
      (make-directory work t)
      (dolist (n '("a" "b"))
        (let ((f (expand-file-name (concat n ".txt") work)))
          (with-temp-file f (insert n))
          (org-upwell-test--claim-to (list :path f :name (concat n ".txt"))
                                     '("T") 'confirmed)))
      (org-upwell-bench (org-upwell-test--marker-at-id file "T"))
      (with-current-buffer "*org-upwell*"
        (let ((header (nth 1 (split-string (substring-no-properties (buffer-string))
                                           "\n"))))
          (should (string-match-p "downloads" header))
          (should (string-match-p (regexp-quote "main?") header)))))))

(ert-deftest org-upwell-test-asking-from-dired-is-not-asking-org-about-dired ()
  "A nil car in `org-refile-targets' means the buffer you are in, and Org
refuses to gather candidates from one that is not in Org mode -- which is
what asking from dired is, and dired is one of the doors this package puts
on the question.  The error was \"Major mode in refile target buffer must be
`org-mode'\", from Org, about a buffer nobody was proposing as an answer."
  (org-upwell-test--with-dir
    (let ((sub (expand-file-name "acme" dir))
          (file (org-upwell-test--write-journal
                 "* NEXT Task\n:PROPERTIES:\n:ID: T1\n:END:\n"))
          (org-refile-targets '((nil :maxlevel . 6)
                                (org-agenda-files :maxlevel . 6))))
      (make-directory sub t)
      (with-current-buffer (find-file-noselect sub)
        (should (derived-mode-p 'dired-mode))
        ;; the buffer in hand is not among the places asked
        (should (equal '((org-agenda-files :maxlevel . 6))
                       (org-upwell--refile-targets-here)))
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (_p coll &rest _) (car (car coll)))))
          (should (markerp (org-upwell--read-any-heading-marker "Which: ")))))
      ;; and from Org the list is whatever was configured, untouched
      (with-current-buffer (find-file-noselect file)
        (org-mode)
        (should (equal org-refile-targets
                       (org-upwell--refile-targets-here))))
      ;; with the current buffer the only thing configured, dropping it
      ;; would leave no list -- the agenda files are the list instead
      (with-current-buffer (find-file-noselect sub)
        (let ((org-refile-targets '((nil :maxlevel . 6))))
          (should (equal '((org-agenda-files :maxlevel . 5))
                         (org-upwell--refile-targets-here))))))))

(ert-deftest org-upwell-test-the-place-can-be-made-where-it-is-named ()
  "Saying where the work will be done is the moment somebody decides to
make a place for it.  A prompt that refused the name would send them out to
dired to make it and back here to say so -- and making a directory is a
change to the disk, so it is asked first."
  (org-upwell-test--with-dir
    (let* ((new (expand-file-name "acme/2026-renewal/" dir))
           (file (org-upwell-test--write-journal
                  "* NEXT Task\n:PROPERTIES:\n:ID: T1\n:END:\n"))
           (marker (org-upwell-test--marker-at-id file "T1"))
           asked)
      (should-not (file-exists-p new))
      (cl-letf (((symbol-function 'y-or-n-p)
                 (lambda (q) (setq asked q) t)))
        (org-upwell--set-working-directory marker new))
      (should (string-match-p "2026-renewal" (or asked "")))
      ;; made, parents and all, and written down
      (should (file-directory-p new))
      (should (org-with-point-at marker
                (org-entry-get (point) "UPWELL_DIR")))
      ;; said no: nothing made, nothing written
      (let ((other (expand-file-name "not-this-one/" dir)))
        (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) nil)))
          (should-error (org-upwell--set-working-directory marker other)
                        :type 'user-error))
        (should-not (file-exists-p other))
        (should (string-match-p "2026-renewal"
                                (org-with-point-at marker
                                  (org-entry-get (point) "UPWELL_DIR"))))))))

(ert-deftest org-upwell-test-the-bench-is-a-strip-and-says-how-tall ()
  "The window it was cut from is the one somebody is actually in, and every
line here is a line taken from there.  A fraction of the host, or a count of
lines for a frame-independent answer, with ten as the floor either way."
  (org-upwell-test--with-dir
    (let ((file (org-upwell-test--write-journal
                 "* NEXT Task\n:PROPERTIES:\n:ID: T1\n:END:\n")))
      (org-upwell--bench-draw
       (org-upwell-domain (org-upwell-test--marker-at-id file "T1")))
      (with-current-buffer "*org-upwell*"
        (cl-letf (((symbol-function 'window-total-height) (lambda (&rest _) 60)))
          (let ((org-upwell-bench-height 0.25))
            (should (= 15 (org-upwell--bench-desired-height
                           (current-buffer) (selected-window)))))
          (let ((org-upwell-bench-height 12))
            (should (= 12 (org-upwell--bench-desired-height
                           (current-buffer) (selected-window)))))
          ;; the floor holds whichever way it is asked for
          (let ((org-upwell-bench-height 2))
            (should (= 10 (org-upwell--bench-desired-height
                           (current-buffer) (selected-window)))))
          (let ((org-upwell-bench-height 0.01))
            (should (= 10 (org-upwell--bench-desired-height
                           (current-buffer) (selected-window))))))))))

(ert-deftest org-upwell-test-every-door-writes-the-same-property ()
  "Three ways in, one act: whichever is used, the heading carries the same
property afterwards and every reader of it answers the same way."
  (org-upwell-test--with-dir
    (let* ((dir (file-name-directory (org-upwell-file)))
           (work (expand-file-name "acme/" dir))
           (file (org-upwell-test--write-journal
                  "* NEXT Task\n:PROPERTIES:\n:ID: T\n:END:\n"))
           (marker (org-upwell-test--marker-at-id file "T")))
      (make-directory work t)
      (org-upwell--set-working-directory marker work)
      (should (equal (file-name-as-directory (expand-file-name work))
                     (file-name-as-directory
                      (expand-file-name
                       (org-with-point-at marker
                         (org-entry-get (point) "UPWELL_DIR"))))))
      ;; and the readers agree
      (should (eq 'marked (cdr (org-upwell-working-directory
                                (org-upwell-domain marker)))))
      ;; a path that is not a directory is refused rather than written
      (let ((f (expand-file-name "not-a-dir.txt" dir)))
        (with-temp-file f (insert "x"))
        (should-error (org-upwell--set-working-directory marker f)
                      :type 'user-error)))))

(ert-deftest org-upwell-test-a-path-with-no-directory-still-has-a-where ()
  "`file-name-directory\=' answers nil for a path with no directory part in
it -- a bare name, or a drive-relative one like \"c:report.xlsx\" -- and a
store holds whatever was sighted, including those.  Empty rather than the
name: the name is already on the line."
  (dolist (path '("report.xlsx" "c:report.xlsx" "x" ""))
    (let ((where (org-upwell--item-where (list :path path :name "n"))))
      (should (stringp where))
      (should (equal "" where))))
  ;; and a path that has one still answers with it
  (should (equal "/tmp" (org-upwell--item-where (list :path "/tmp/a.txt")))))

(ert-deftest org-upwell-test-one-unmeasurable-item-does-not-take-the-grid ()
  "The grid sizes its columns over the whole store now -- what is held and
what is attached to nothing -- so an item no heading ever claimed is
measured on every draw.  One of them that could not be measured took the
whole buffer with it, and nothing had claimed it to put it on screen."
  (org-upwell-test--with-dir
    (let ((file (org-upwell-test--family)))
      (org-upwell-test--claim-to (list :url "https://x/a" :name "held")
                                 '("A") 'confirmed)
      (org-upwell-save (list :path "report.xlsx" :name "report.xlsx"))
      (org-upwell-matrix (org-upwell-test--marker-at-id file "B"))
      (with-current-buffer org-upwell-matrix-buffer
        (let ((text (substring-no-properties (buffer-string))))
          (should (string-match-p "held" text))
          (should (string-match-p "report.xlsx" text)))))))

(ert-deftest org-upwell-test-a-column-is-exactly-its-width ()
  "A column is a promise about where the next one starts.  Padding alone
kept it only for values that happened to be short enough, and one that was
not pushed every column after it along its own row."
  (should (equal "ab    " (org-upwell--column "ab" 6)))
  (should (equal "      " (org-upwell--column nil 6)))
  (should (= 6 (string-width (org-upwell--column "a very long value" 6))))
  (should (= 6 (string-width (org-upwell--column "日本語のとても長い値" 6)))))

(ert-deftest org-upwell-test-a-word-too-long-is-not-the-word ()
  "`file-name-extension' answers with whatever follows the last dot, so a
folder called \"acme v1.2 handover\" has an extension of \"2 handover\".
Reading that as the kind of thing a row is says nothing and costs the row
its shape."
  (should (equal "xlsx" (org-upwell-form (list :path "/tmp/a.xlsx"))))
  ;; the folder itself, whose own name carries the dot
  (should (equal "2 handover"
                 (file-name-extension "/srv/share/acme v1.2 handover")))
  (should (equal "file" (org-upwell-form
                         (list :path "/srv/share/acme v1.2 handover"))))
  (should (equal "file" (org-upwell-form (list :path "/tmp/plain"))))
  ;; a directory says so whatever its name looks like
  (should (equal "dir" (org-upwell-form
                        (list :path "/srv/acme v1.2 handover" :kind "dir")))))

(ert-deftest org-upwell-test-a-long-form-does-not-move-the-grid ()
  "The marks have to stand under their numbers, whatever the rows are
called: a record written before the kind field existed reads as a file, and
its folder name is then read for an extension."
  (org-upwell-test--with-dir
    (let ((file (org-upwell-test--family)))
      (org-upwell-test--claim-to (list :url "https://x/a" :name "short")
                                 '("A") 'confirmed)
      (org-upwell-test--claim-to
       (list :path "/srv/share/acme v1.2 handover" :name "notes")
       '("A") 'confirmed)
      (org-upwell-matrix (org-upwell-test--marker-at-id file "B"))
      (with-current-buffer org-upwell-matrix-buffer
        ;; both are claimed to "NEXT First", which is column 2 of the grid.
        ;; Read the character standing there rather than the column point
        ;; can be moved to: moving to a fixed column says nothing about
        ;; what was drawn at it.
        (dolist (name '("short" "notes"))
          (goto-char (point-min))
          (should (search-forward name nil t))
          (beginning-of-line)
          (move-to-column (+ org-upwell-matrix-grid-column 2))
          (should (equal (cdr (assq 'confirmed org-upwell-matrix-glyphs))
                         (string (char-after)))))))))

(ert-deftest org-upwell-test-forgetting-from-the-grid-removes-it ()
  "`org-upwell-forget' takes the record and reads its id out of it.  Handed
the id instead it found nothing to read, deleted nothing, and said nothing
-- the row was still there after answering yes."
  (org-upwell-test--with-dir
    (let ((file (org-upwell-test--family)))
      (org-upwell-test--claim-to (list :url "https://x/a" :name "doomed")
                                 '("A") 'confirmed)
      (org-upwell-matrix (org-upwell-test--marker-at-id file "B"))
      (with-current-buffer org-upwell-matrix-buffer
        (goto-char (point-min))
        (should (search-forward "doomed" nil t))
        (beginning-of-line)
        (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
          (org-upwell-matrix-forget))
        (should-not (string-match-p "doomed"
                                    (substring-no-properties (buffer-string)))))
      (should-not (seq-find (lambda (m) (equal (plist-get m :name) "doomed"))
                            (org-upwell-live-items))))))

(ert-deftest org-upwell-test-open-all-asks-above-the-cap ()
  "The bench is the one place that opens in bulk, so it is the one place
that has to say how many first.  `org-upwell-bench-open-max\=' is the number
above which it asks; the number is the whole warning, because what is about
to happen is that many applications starting at once."
  (org-upwell-test--with-dir
    (let* ((file (org-upwell-test--write-journal
                  "* NEXT Task\n:PROPERTIES:\n:ID: T1\n:END:\n"))
           (mk (org-upwell-test--heading-marker file))
           (opened 0)
           (asked nil))
      (dolist (name '("a.txt" "b.txt" "c.txt" "d.txt"))
        (let ((p (expand-file-name name dir)))
          (write-region "x" nil p)
          (org-upwell-claim
           (org-upwell-save (list :path p :name name :provenance "pin"))
           "T1" 'confirmed)))
      (org-upwell--bench-draw (org-upwell-domain mk))
      (with-current-buffer "*org-upwell*"
        (cl-letf (((symbol-function 'org-upwell-open)
                   (lambda (&rest _) (setq opened (1+ opened))))
                  ((symbol-function 'y-or-n-p)
                   (lambda (prompt) (setq asked prompt) nil)))
          ;; under the cap: no question, and it opens
          (let ((org-upwell-bench-open-max 8))
            (org-upwell-bench-open-all))
          (should-not asked)
          (should (= 4 opened))
          ;; over it: it asks, and "no" opens nothing
          (setq opened 0)
          (let ((org-upwell-bench-open-max 3))
            (should-error (org-upwell-bench-open-all) :type 'user-error))
          (should (string-match-p "4" (or asked "")))
          (should (= 0 opened)))))))

(ert-deftest org-upwell-test-a-bench-can-bring-one-thing-in ()
  "The listing could only ever gain what the watcher happened to see under
this heading, or what another heading handed over.  Standing on the bench
that wants a document and naming it is the way round a person actually
works, and it was the one direction missing."
  (org-upwell-test--with-dir
    (let ((file (org-upwell-test--family)))
      (org-upwell-test--claim-to (list :url "https://x/z" :name "wanted")
                                 '("X") 'confirmed)
      (org-upwell--bench-draw
       (org-upwell-domain (org-upwell-test--marker-at-id file "A")))
      (with-current-buffer "*org-upwell*"
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (_p coll &rest _)
                     (seq-find (lambda (l) (string-match-p "wanted" l)) coll))))
          (org-upwell-bench-add))
        (should (string-match-p
                 "wanted" (substring-no-properties (buffer-string)))))
      (should (eq 'confirmed
                  (org-upwell-claim-status
                   (plist-get (org-upwell-find :url "https://x/z") :claims)
                   "A"))))))

(ert-deftest org-upwell-test-bringing-one-in-needs-something-to-bring ()
  "A prompt with nothing in it reads as a broken key.  Say which it is."
  (org-upwell-test--with-dir
    (let ((file (org-upwell-test--family)))
      (org-upwell-test--claim-to (list :url "https://x/a" :name "held")
                                 '("A") 'confirmed)
      (org-upwell--bench-draw
       (org-upwell-domain (org-upwell-test--marker-at-id file "A")))
      (with-current-buffer "*org-upwell*"
        (should-error (org-upwell-bench-add) :type 'user-error)))))

(ert-deftest org-upwell-test-copying-to-another-heading-keeps-it-here ()
  "`R\=' hands a thing over: it says no here.  The same document is often what
two tasks are both about, and the only way to say so was to hand it over and
fetch it back."
  (org-upwell-test--with-dir
    (let ((file (org-upwell-test--family)))
      (org-upwell-test--claim-to (list :url "https://x/a" :name "shared")
                                 '("A") 'confirmed)
      (org-upwell--bench-draw
       (org-upwell-domain (org-upwell-test--marker-at-id file "A")))
      (with-current-buffer "*org-upwell*"
        (goto-char (point-min))
        (should (re-search-forward "shared" nil t))
        (beginning-of-line)
        (cl-letf (((symbol-function 'org-upwell--reassign-candidates)
                   (lambda () (list (cons "NEXT Second"
                                          (org-upwell-test--marker-at-id
                                           file "B")))))
                  ((symbol-function 'completing-read)
                   (lambda (&rest _) "NEXT Second")))
          (org-upwell-bench-copy-to)))
      (let ((claims (plist-get (org-upwell-find :url "https://x/a") :claims)))
        (should (eq 'confirmed (org-upwell-claim-status claims "B")))
        (should (eq 'confirmed (org-upwell-claim-status claims "A")))))))

(ert-deftest org-upwell-test-the-grid-opens-the-row-it-is-read-on ()
  "A grid says which headings hold a thing and where it is, and neither
settles whether it is the right one.  Opening it is how that gets settled,
and the keys are the bench's for the same two acts."
  (org-upwell-test--with-dir
    (let* ((file (org-upwell-test--family))
           (doc (expand-file-name "report.xlsx" dir))
           opened revealed)
      (with-temp-file doc (insert "x"))
      (org-upwell-test--claim-to (list :path doc :name "report.xlsx")
                                 '("A") 'confirmed)
      (org-upwell-matrix (org-upwell-test--marker-at-id file "A"))
      (with-current-buffer org-upwell-matrix-buffer
        (goto-char (point-min))
        (should (re-search-forward "report.xlsx" nil t))
        (beginning-of-line)
        (cl-letf (((symbol-function 'org-upwell--open-path-external)
                   (lambda (p) (setq opened p)))
                  ((symbol-function 'org-upwell--reveal-external)
                   (lambda (p) (setq revealed p))))
          (org-upwell-matrix-open)
          (should (equal doc opened))
          (org-upwell-open-directory)
          (should (equal doc revealed))))
      ;; Three keys for three questions: the thing, its record, the heading.
      ;; RET opens what the line names, as it does on the bench.
      (should (eq (lookup-key org-upwell-matrix-mode-map (kbd "RET"))
                  #'org-upwell-matrix-open))
      (should (eq (lookup-key org-upwell-matrix-mode-map (kbd "TAB"))
                  #'org-upwell-matrix-visit-store))
      (should (eq (lookup-key org-upwell-matrix-mode-map (kbd "v"))
                  #'org-upwell-matrix-goto))
      (should (eq (lookup-key org-upwell-matrix-mode-map (kbd "^"))
                  #'org-upwell-open-directory)))))

(ert-deftest org-upwell-test-the-grid-goes-to-two-different-headings ()
  "A row is a heading in the store and a column is a heading of your own,
and they are in different files.  One key each, because \"go to the
heading\" is two questions here and answering the wrong one lands the
cursor in a file the reader was not asking about."
  (org-upwell-test--with-dir
    (let ((file (org-upwell-test--family)))
      (org-upwell-test--claim-to (list :url "https://x/a" :name "thing")
                                 '("A") 'confirmed)
      (org-upwell-matrix (org-upwell-test--marker-at-id file "A"))
      (with-current-buffer org-upwell-matrix-buffer
        (goto-char (point-min))
        (should (re-search-forward "thing" nil t))
        (beginning-of-line)
        (org-upwell-matrix-visit-store)
        (should (equal (org-upwell-file) (buffer-file-name)))
        (should (equal "thing" (org-get-heading t t t t))))
      (with-current-buffer org-upwell-matrix-buffer
        (org-upwell-matrix--goto-first-cell)
        (org-upwell-matrix-goto)
        (should (equal file (buffer-file-name)))
        ;; the first column, which is the family root
        (should (equal "Project" (org-get-heading t t t t)))))))

(ert-deftest org-upwell-test-the-grid-says-there-is-no-row-here ()
  "Off the rows -- on the list of headings above the grid -- there is no
thing to open.  Say which it is: passed on, the nothing becomes \"no live
appearance for nil\", which names neither the key nor the cursor."
  (org-upwell-test--with-dir
    (let ((file (org-upwell-test--family)))
      (org-upwell-test--claim-to (list :url "https://x/a" :name "a")
                                 '("A") 'confirmed)
      (org-upwell-matrix (org-upwell-test--marker-at-id file "A"))
      (with-current-buffer org-upwell-matrix-buffer
        (goto-char (point-min))
        (should (equal '(user-error "Nothing on this row")
                       (should-error (org-upwell-matrix-open)
                                     :type 'user-error)))
        (should (equal '(user-error "Nothing on this row")
                       (should-error (org-upwell-matrix-visit-store)
                                     :type 'user-error)))
        (should-error (org-upwell-open-directory) :type 'user-error)))))

(ert-deftest org-upwell-test-a-bench-can-be-pointed-at-another-heading ()
  "Reading one heading's listing is when the next heading comes to mind.
The way to it was to leave the bench; now it is a key on it, and the same
key the grid uses for the same act."
  (org-upwell-test--with-dir
    (let ((file (org-upwell-test--family)))
      (org-upwell-test--claim-to (list :url "https://x/a" :name "first")
                                 '("A") 'confirmed)
      (org-upwell-test--claim-to (list :url "https://x/b" :name "second")
                                 '("B") 'confirmed)
      (org-upwell--bench-draw
       (org-upwell-domain (org-upwell-test--marker-at-id file "A")))
      (with-current-buffer "*org-upwell*"
        (should (string-match-p "first" (substring-no-properties
                                         (buffer-string))))
        (cl-letf (((symbol-function 'org-upwell--read-heading-marker)
                   (lambda () (org-upwell-test--marker-at-id file "B"))))
          (org-upwell-bench-other-heading))
        (let ((text (substring-no-properties (buffer-string))))
          (should (string-match-p "second" text))
          (should-not (string-match-p "first" text))
          (should (equal "B" (plist-get org-upwell-bench-domain :id)))))
      (should (eq (lookup-key org-upwell-bench-mode-map (kbd "f"))
                  #'org-upwell-bench-other-heading)))))

(ert-deftest org-upwell-test-r-reads-the-store-and-R-reassigns ()
  "`r\=' is the key a bench left open while the clock runs needs: the watcher
keeps sighting things and the sync keeps attributing them, so the list goes
quietly out of date.  Reassign, which used to hold `r\=', moves up a case."
  (should (eq (lookup-key org-upwell-bench-mode-map (kbd "r"))
              #'org-upwell-bench-redraw))
  (should (eq (lookup-key org-upwell-bench-mode-map (kbd "R"))
              #'org-upwell-bench-reassign))
  (should (eq (lookup-key org-upwell-bench-mode-map (kbd "i"))
              #'org-upwell-bench-add))
  (should (eq (lookup-key org-upwell-bench-mode-map (kbd "Y"))
              #'org-upwell-bench-copy-to)))

(ert-deftest org-upwell-test-redraw-takes-in-a-fresh-sighting ()
  "A sighting is not a claim: the timer is what intersects the two, and it
runs once a minute.  Reading the store without asking would show what the
last timer happened to catch, so the directory you walked into a moment
ago would not be there and the key would look broken."
  (org-upwell-test--with-dir
    (let* ((here (expand-file-name "acme" dir))
           (file (org-upwell-test--write-journal
                  "* NEXT Task\n:PROPERTIES:\n:ID: T1\n:END:\n"))
           (mk (org-upwell-test--heading-marker file))
           (now (float-time)))
      (make-directory here t)
      (org-upwell--bench-draw (org-upwell-domain mk))
      ;; a clock that is running now, and a sighting inside it -- but no sync
      (org-with-point-at mk
        (org-clock-in nil (seconds-to-time (- now 600))))
      (unwind-protect
          (progn
            (org-upwell-trace-write :path here :kind "dir")
            (with-current-buffer "*org-upwell*"
              (goto-char (point-min))
              (should-not (search-forward "acme" nil t))
              (org-upwell-bench-redraw)
              (goto-char (point-min))
              (should (search-forward "acme" nil t))))
        (let ((org-upwell-review-on-clock-out nil))
          (org-clock-out))))))

(ert-deftest org-upwell-test-redraw-picks-up-what-the-clock-attributed ()
  "And it really re-reads: a claim written behind the bench's back -- which
is what `org-upwell-sync\=' does every minute while the clock runs -- is on
the list after `r\=' and was not before."
  (org-upwell-test--with-dir
    (let* ((file (org-upwell-test--write-journal
                  "* NEXT Task\n:PROPERTIES:\n:ID: T1\n:END:\n"))
           (mk (org-upwell-test--heading-marker file))
           (p (expand-file-name "late.txt" dir)))
      (org-upwell--bench-draw (org-upwell-domain mk))
      (with-current-buffer "*org-upwell*"
        (goto-char (point-min))
        (should-not (search-forward "late.txt" nil t))
        (write-region "x" nil p)
        (org-upwell-claim
         (org-upwell-save (list :path p :name "late.txt" :provenance "clock"))
         "T1" 'provisional)
        (org-upwell-bench-redraw)
        (goto-char (point-min))
        (should (search-forward "late.txt" nil t))))))

(ert-deftest org-upwell-test-the-legend-names-only-live-commands ()
  "A foot that names a command nobody can run is worse than no foot."
  (should org-upwell-bench-commands)
  (pcase-dolist (`(,command ,scope ,what) org-upwell-bench-commands)
    (should (commandp command))
    (should (memq scope '(thing held page)))
    (should (stringp what))
    (should (<= (string-width what) 24))))

(ert-deftest org-upwell-test-the-legend-reads-the-keymap ()
  "The keys are read from the keymap rather than written down, because a
configuration is expected to move them -- this package's own dotfiles put
`g\=' back on motion -- and a printed key would then be a printed lie."
  (let ((moved (with-temp-buffer
                 (use-local-map
                  (let ((map (make-sparse-keymap)))
                    (define-key map (kbd "Z") #'org-upwell-bench-open-all)
                    map))
                 (substring-no-properties (org-upwell--bench-legend 80)))))
    (should (string-match-p "Z +open every one" moved)))
  (let ((usual (with-temp-buffer
                 (use-local-map org-upwell-bench-mode-map)
                 (substring-no-properties (org-upwell--bench-legend 80)))))
    (should (string-match-p "a +open every one" usual))
    (should (string-match-p "R +hand to another heading" usual))))

(ert-deftest org-upwell-test-the-legend-fits-a-narrow-bench ()
  "The bench is half a window wide and truncates rather than wraps, so a
line too long is not a line that wraps -- it is a line whose end nobody
ever sees.  It falls back to one column, and to shorter wording, rather
than off the edge."
  (dolist (width '(80 60 46 40 30 24))
    (with-temp-buffer
      (use-local-map org-upwell-bench-mode-map)
      (dolist (line (split-string
                     (substring-no-properties (org-upwell--bench-legend width))
                     "\n"))
        (should (<= (string-width line) width))))))

(ert-deftest org-upwell-test-the-legend-separates-row-from-page ()
  "A row command pressed on the title line says only that there is nothing
there, which is a puzzle rather than an explanation.  So the foot says which
is which."
  (with-temp-buffer
    (use-local-map org-upwell-bench-mode-map)
    (let* ((text (substring-no-properties (org-upwell--bench-legend 80)))
           (split (string-search "on the bench" text)))
      (should split)
      (should (< (string-search "keep it here" text) split))
      (should (> (string-search "add a URL" text) split)))))

(ert-deftest org-upwell-test-the-old-expand-names-still-answer ()
  "The bench is the noun this package has, and `expand\=' was the verb from
when asking for a heading meant opening its files.  Renamed, not removed: a
configuration that bound the old name keeps working, and hears about it from
the byte-compiler rather than from a void-function at the keyboard."
  (dolist (pair '((org-upwell-expand . org-upwell-bench)
                  (org-upwell-expand-clock . org-upwell-bench-clock)
                  (org-upwell-expand-id . org-upwell-bench-id)))
    (should (fboundp (car pair)))
    (should (eq (indirect-function (car pair)) (indirect-function (cdr pair)))))
  (dolist (pair '((org-upwell-expand-max . org-upwell-bench-open-max)
                  (org-upwell-expand-open-location . org-upwell-bench-open-location)
                  (org-upwell-expand-clock-in . org-upwell-bench-clock-in)
                  (org-upwell-last-expanded-id . org-upwell-last-bench-id)))
    (should (eq (indirect-variable (car pair)) (cdr pair))))
  ;; and the file answers to the name a `require' may still use
  (should (featurep 'org-upwell-expand)))

(ert-deftest org-upwell-test-the-protocol-still-takes-expand ()
  "A URL already in somebody\='s bookmarks is not something a rename breaks."
  (org-upwell-test--with-dir
    (let ((file (org-upwell-test--write-journal
                 "* NEXT Task\n:PROPERTIES:\n:ID: T1\n:END:\n"))
          (seen nil))
      (org-id-add-location "T1" file)
      (cl-letf (((symbol-function 'org-upwell-bench-id)
                 (lambda (id) (setq seen id))))
        (org-upwell-protocol (list :expand "T1"))
        (should (equal seen "T1"))
        (setq seen nil)
        (org-upwell-protocol (list :bench "T1"))
        (should (equal seen "T1"))))))

(ert-deftest org-upwell-test-the-old-directory-names-still-answer ()
  "Renamed, not removed: a configuration that called them by the old name
keeps working, and finds out from the byte-compiler rather than from a
void-function at the keyboard."
  (should (fboundp 'org-upwell-open-folder))
  (should (fboundp 'org-upwell-trace-folder-p))
  (should (eq (indirect-function 'org-upwell-open-folder)
              (indirect-function 'org-upwell-open-directory)))
  (should (eq (indirect-function 'org-upwell-trace-folder-p)
              (indirect-function 'org-upwell-trace-directory-p))))

;;;; Kind, and the round trip a property has to survive

(ert-deftest org-upwell-test-one-directory-is-one-record ()
  "A directory arrives with a separator on the end from one watcher and
without it from another, and identity is exact string equality.  Trimmed
on the way in, so pinning it and then walking through it do not leave two
rows for one place."
  (org-upwell-test--with-dir
    (let ((sub (expand-file-name "papers" dir)))
      (make-directory sub t)
      (org-upwell-save (list :path (file-name-as-directory sub)))
      (org-upwell-save (list :path sub))
      (should (= 1 (length (org-upwell-items))))
      (should (equal sub (plist-get (car (org-upwell-items)) :path))))))

(ert-deftest org-upwell-test-a-directory-says-the-place-above-it ()
  "The where column answers \"which of the two same-named things is this\".
For a file that is the directory holding it; for a directory it has to be
the one above, or the row says its own name twice."
  (should (equal "/tmp/a/b"
                 (org-upwell--item-where (list :path "/tmp/a/b/c.xlsx"))))
  (should (equal "/tmp/a"
                 (org-upwell--item-where (list :path "/tmp/a/b" :kind "dir")))))

(ert-deftest org-upwell-test-a-directory-opens-in-dired ()
  "Opening a directory, in Emacs, is dired.  `org-upwell-open-function\=' is
a policy about which extensions belong to the OS and which to Emacs, and a
directory has no extension for it to have an opinion about."
  (org-upwell-test--with-dir
    (let ((sub (expand-file-name "papers" dir)))
      (make-directory sub t)
      (let ((item (org-upwell-save (list :path sub)))
            (org-upwell-open-function
             (lambda (_) (error "the file policy must not be asked"))))
        (org-upwell-open item)
        ;; a dired buffer has no `buffer-file-name', so it is found by what
        ;; it is showing rather than by the file it visits
        (should (seq-find
                 (lambda (b)
                   (with-current-buffer b
                     (and (derived-mode-p 'dired-mode)
                          (equal (file-name-as-directory sub)
                                 (expand-file-name default-directory)))))
                 (buffer-list)))))))


(ert-deftest org-upwell-test-kind-goes-in-and-comes-back-the-same ()
  "A property value is a string.  A field that goes in as a symbol comes
back as a string and never compares equal to itself, which makes every
save think the heading changed -- so the store is rewritten on a pass
that changed nothing."
  (org-upwell-test--with-dir
    (let* ((sub (expand-file-name "papers" dir))
           (file (expand-file-name "quote.csv" dir)))
      (make-directory sub t)
      (write-region "x" nil file)
      (should (equal "dir" (plist-get (org-upwell-save (list :path sub)) :kind)))
      (should (equal "file" (plist-get (org-upwell-save (list :path file)) :kind)))
      ;; and it reads back as the same string, not as a symbol
      (should (equal "dir" (plist-get (org-upwell-find :path sub) :kind)))
      (should (org-upwell-directory-item-p (org-upwell-find :path sub)))
      (should-not (org-upwell-directory-item-p (org-upwell-find :path file))))))

(ert-deftest org-upwell-test-a-stale-item-saved-twice-writes-once ()
  "The whole reason the round trip matters.  `:stale\=' went in as t and came
back as \"t\", so every save of a stale item called the heading changed and
sent the store to disk again."
  (org-upwell-test--with-dir
    (let ((path (expand-file-name "quote.csv" dir))
          (writes 0)
          (orig (symbol-function 'save-buffer)))
      (write-region "x" nil path)
      (org-upwell-save (list :path path :stale t))
      (cl-letf (((symbol-function 'save-buffer)
                 (lambda (&rest a) (setq writes (1+ writes)) (apply orig a))))
        (org-upwell-save (list :path path :stale t)))
      (should (= 0 writes)))))

(ert-deftest org-upwell-test-a-record-from-before-the-field-gets-one ()
  "A store written before `UPWELL_KIND\=' existed carries none.  The next
sighting has to fill it in, which it only does if the field is one of the
things a save compares."
  (org-upwell-test--with-dir
    (let ((sub (expand-file-name "papers" dir)))
      (make-directory sub t)
      (org-upwell-save (list :path sub))
      ;; make it look like a record from before the field
      (with-current-buffer (find-file-noselect (org-upwell-file))
        (goto-char (point-min))
        (should (search-forward org-upwell-prop-kind nil t))
        (org-back-to-heading t)
        (org-entry-delete (point) org-upwell-prop-kind)
        (save-buffer))
      (should-not (plist-get (org-upwell-find :path sub) :kind))
      (org-upwell-save (list :path sub))
      (should (equal "dir" (plist-get (org-upwell-find :path sub) :kind))))))

(ert-deftest org-upwell-test-a-record-without-a-kind-reads-as-a-file ()
  "Written before the field existed.  It answers \"file\" until the next
sighting fills it in, rather than costing a stat on every walk of the
store -- one of these paths may be on a file server."
  (should (equal "file" (org-upwell-kind (list :path "/anywhere"))))
  (should-not (org-upwell-directory-item-p (list :path "/anywhere"))))

;;;; What Emacs itself sees

(ert-deftest org-upwell-test-a-written-trace-reads-back ()
  "Emacs writes into the file the watcher writes, so the reader must not be
able to tell them apart.  Built with `json-encode\=' rather than by hand
because the path that would break a hand-built line -- a quote, a
backslash, a character outside ASCII -- is a path somebody really has."
  (org-upwell-test--with-dir
    (dolist (name (list "plain.txt"
                        "with space.txt"
                        "with \"quote\".txt"
                        "納品スケジュール.xlsx"))
      (let ((path (expand-file-name name dir)))
        (org-upwell-trace-write :path path :kind "file")))
    (let* ((traces (org-upwell-read-trace-file (org-upwell-trace-file)))
           (paths (mapcar (lambda (tr) (plist-get tr :path)) traces)))
      (should (= 4 (length traces)))
      (dolist (name (list "plain.txt" "with space.txt"
                          "with \"quote\".txt" "納品スケジュール.xlsx"))
        (should (member (expand-file-name name dir) paths)))
      ;; and the fields the watcher writes are all there
      (let ((one (car traces)))
        (should (numberp (plist-get one :ts)))
        (should (equal "Emacs" (plist-get one :app)))
        (should (eq 'file (plist-get one :kind)))))))

(ert-deftest org-upwell-test-a-written-directory-keeps-its-kind ()
  "`kind\=' is the one field that says a directory is a directory when the
path no longer exists to be asked."
  (org-upwell-test--with-dir
    (org-upwell-trace-write :path (expand-file-name "gone" dir) :kind "dir")
    (let ((tr (car (org-upwell-read-trace-file (org-upwell-trace-file)))))
      (should (eq 'dir (plist-get tr :kind))))))

(ert-deftest org-upwell-test-dired-is-written-down-once ()
  "The directory dired is showing is the thing nothing else can see.  Written
when it changes, and not again while you stay -- the rule the watcher
follows, for the same reason."
  (org-upwell-test--with-dir
    (let ((org-upwell-sight--buffer nil)
          (org-upwell-sight--payload nil)
          (here (expand-file-name "acme" dir)))
      (make-directory here t)
      (dired here)
      (unwind-protect
          (progn
            (org-upwell-sight--update)
            (should (= 1 (length (org-upwell-read-trace-file
                                  (org-upwell-trace-file)))))
            ;; staying is silent, even after the buffer pointer is forgotten
            (setq org-upwell-sight--buffer nil)
            (org-upwell-sight--update)
            (should (= 1 (length (org-upwell-read-trace-file
                                  (org-upwell-trace-file)))))
            (let ((tr (car (org-upwell-read-trace-file
                            (org-upwell-trace-file)))))
              (should (eq 'dir (plist-get tr :kind)))
              ;; no trailing separator: the shape the store keeps
              (should (equal here (plist-get tr :path)))))
        (kill-buffer (current-buffer))))))

(ert-deftest org-upwell-test-only-work-files-are-written-down ()
  "A file under the roots is work.  One outside them is a configuration
file, a library, or this package's own store, and a bench buried in those
would be worse than a bench missing a file."
  (org-upwell-test--with-dir
    (let* ((work (expand-file-name "work" dir))
           (elsewhere (expand-file-name "elsewhere" dir))
           (org-upwell-search-roots (list work)))
      (make-directory work t)
      (make-directory elsewhere t)
      (dolist (case (list (cons (expand-file-name "quote.csv" work) t)
                          (cons (expand-file-name "init.el" elsewhere) nil)
                          ;; the store, even when it sits in a root
                          (cons (org-upwell-file) nil)))
        (let ((path (car case))
              (wanted (cdr case))
              (org-upwell-sight--buffer nil)
              (org-upwell-sight--payload nil))
          (make-directory (file-name-directory path) t)
          (write-region "x" nil path)
          (let ((buf (find-file-noselect path)))
            (unwind-protect
                (with-current-buffer buf
                  (should (eq wanted
                              (and (org-upwell-sight--payload) t))))
              (kill-buffer buf))))))))

(ert-deftest org-upwell-test-what-emacs-saw-is-claimed-like-anything-else ()
  "The whole point of writing into the watcher's own file: nothing
downstream is told which process saw the thing."
  (org-upwell-test--with-dir
    (let* ((work (expand-file-name "work" dir))
           (org-upwell-search-roots (list work))
           (sheet (expand-file-name "quote.csv" work))
           (file (org-upwell-test--write-journal
                  "* NEXT Task\n:PROPERTIES:\n:ID: T1\n:END:\n"))
           (mk (org-upwell-test--heading-marker file))
           (now (current-time)))
      (make-directory work t)
      (write-region "x" nil sheet)
      (let ((buf (find-file-noselect sheet))
            (org-upwell-sight--buffer nil)
            (org-upwell-sight--payload nil))
        (unwind-protect
            (with-current-buffer buf (org-upwell-sight--update))
          (kill-buffer buf)))
      (org-upwell-claim-interval mk (time-subtract now 3600)
                                 (time-add now 60))
      (should (equal (list "quote.csv")
                     (mapcar (lambda (m) (plist-get m :name))
                             (org-upwell-claimed-to "T1")))))))

(ert-deftest org-upwell-test-a-dired-directory-reaches-the-heading ()
  "End to end, and the reason this half of capture exists.  The resident
watcher has no branch for Emacs, so a person who does their directory work
in dired had nothing recorded at all -- and the directory that was
recorded by the other watchers was thrown away before it could be claimed.
Both halves have to hold for this to pass."
  (org-upwell-test--with-dir
    (let* ((here (expand-file-name "acme" dir))
           (file (org-upwell-test--write-journal
                  "* NEXT Task\n:PROPERTIES:\n:ID: T1\n:END:\n"))
           (mk (org-upwell-test--heading-marker file))
           (now (current-time)))
      (make-directory here t)
      (dired here)
      (unwind-protect
          (let ((org-upwell-sight--buffer nil)
                (org-upwell-sight--payload nil))
            (org-upwell-sight--update))
        (kill-buffer (current-buffer)))
      (org-upwell-claim-interval mk (time-subtract now 3600)
                                 (time-add now 60))
      (let ((claimed (org-upwell-claimed-to "T1")))
        (should (equal (list "acme") (mapcar (lambda (m) (plist-get m :name))
                                             claimed)))
        (should (org-upwell-directory-item-p (car claimed)))
        (should (equal here (plist-get (car claimed) :path)))))))

(ert-deftest org-upwell-test-sight-mode-is-on-with-the-mode ()
  "Nothing to configure: the watcher cannot see in here, so Emacs looking at
itself is part of catching the hour, not an extra."
  (let ((was org-upwell-mode))
    (unwind-protect
        (progn
          (org-upwell-mode 1)
          (should org-upwell-sight-mode)
          (should (memq #'org-upwell-sight--update post-command-hook))
          (org-upwell-mode -1)
          (should-not org-upwell-sight-mode)
          (should-not (memq #'org-upwell-sight--update post-command-hook)))
      (org-upwell-mode (if was 1 -1)))))

;;;; What a row says it is

(ert-deftest org-upwell-test-the-form-column-says-what-it-can ()
  "The extension when it is known, because that is the most anybody can
say in six columns.  A word for the kind only when there is no extension
to read: a SharePoint short link says which application opens it and
nothing else, and an .aspx is a page whatever it is called."
  (dolist (case '(("pptx"   :path "/a/b/deck.pptx")
                  ("xlsx"   :path "/a/b/quote.XLSX")
                  ("file"   :path "/a/b/notes")
                  ("dir"    :path "/a/b/papers" :kind "dir")
                  ("slides" :url "https://c.sharepoint.com/:p:/r/s/Doc.aspx?d=x")
                  ("sheet"  :url "https://c.sharepoint.com/:x:/r/s/Doc.aspx?d=x")
                  ("pptx"   :url "https://c.sharepoint.com/s/_layouts/15/Doc.aspx?d=x&file=deck.pptx")
                  ("page"   :url "https://c.sharepoint.com/sites/s/SitePages/plan.aspx")
                  ("pdf"    :url "https://example.com/vendor/manual.pdf")
                  ("page"   :url "https://example.com/news")))
    (should (equal (car case) (org-upwell-form (cdr case))))))

(ert-deftest org-upwell-test-the-protocol-and-the-column-read-one-table ()
  "Two tables of what a URL opens in would disagree the first time one of
them was added to."
  (should (equal "excel" (org-upwell-office-app "https://c/:x:/r/s/x")))
  (should (string-prefix-p "ms-excel:ofe|u|"
                           (org-upwell-mint-office "https://c/:x:/r/s/x")))
  (should-not (org-upwell-office-app "https://example.com/news"))
  (should-not (org-upwell-mint-office "https://example.com/news")))

(ert-deftest org-upwell-test-directories-are-listed-above-files ()
  "Sorted in among the files, the place the work is kept moves every time a
file is added.  Above them it is always in the same place."
  (org-upwell-test--with-dir
    (let* ((sub (expand-file-name "acme" dir))
           (sheet (expand-file-name "quote.xlsx" dir))
           (file (org-upwell-test--write-journal
                  "* NEXT Task\n:PROPERTIES:\n:ID: T1\n:END:\n"))
           (mk (org-upwell-test--heading-marker file)))
      (make-directory sub t)
      (write-region "x" nil sheet)
      (dolist (p (list sheet sub))
        (org-upwell-claim (org-upwell-save (list :path p)) "T1" 'confirmed))
      (org-upwell--bench-draw (org-upwell-domain mk))
      (with-current-buffer "*org-upwell*"
        (let ((text (substring-no-properties (buffer-string))))
          (should (< (string-search "Directories" text)
                     (string-search "Files" text)))
          (should (< (string-search "acme" text)
                     (string-search "quote.xlsx" text))))))))

(ert-deftest org-upwell-test-an-empty-section-still-says-so ()
  "A heading with nothing under it is what says the question has not been
answered yet -- there is a key for answering it."
  (org-upwell-test--with-dir
    (let* ((sheet (expand-file-name "quote.xlsx" dir))
           (file (org-upwell-test--write-journal
                  "* NEXT Task\n:PROPERTIES:\n:ID: T1\n:END:\n"))
           (mk (org-upwell-test--heading-marker file)))
      (write-region "x" nil sheet)
      (org-upwell-claim (org-upwell-save (list :path sheet)) "T1" 'confirmed)
      (org-upwell--bench-draw (org-upwell-domain mk))
      (with-current-buffer "*org-upwell*"
        (let ((text (substring-no-properties (buffer-string))))
          (should (string-match-p "Directories\n  (none)" text))
          (should (string-search "quote.xlsx" text)))))))

(ert-deftest org-upwell-test-both-sections-share-one-set-of-columns ()
  "One width for both, computed over every row, or the columns step at the
break."
  (org-upwell-test--with-dir
    (let* ((sub (expand-file-name "a" dir))
           (sheet (expand-file-name "a-very-long-file-name-indeed.xlsx" dir))
           (file (org-upwell-test--write-journal
                  "* NEXT Task\n:PROPERTIES:\n:ID: T1\n:END:\n"))
           (mk (org-upwell-test--heading-marker file)))
      (make-directory sub t)
      (write-region "x" nil sheet)
      (dolist (p (list sheet sub))
        (org-upwell-claim (org-upwell-save (list :path p :provenance "pin"))
                          "T1" 'confirmed))
      (org-upwell--bench-draw (org-upwell-domain mk))
      (with-current-buffer "*org-upwell*"
        (goto-char (point-min))
        (let (columns)
          (while (not (eobp))
            (when (org-upwell--bench-item-at-point)
              (beginning-of-line)
              ;; where the provenance column starts
              (when (re-search-forward "  \\(pin\\|trace\\)" (line-end-position) t)
                (push (- (match-beginning 0) (line-beginning-position))
                      columns)))
            (forward-line 1))
          (should (= 2 (length columns)))
          (should (= (car columns) (cadr columns))))))))

(ert-deftest org-upwell-test-marking-steps-over-a-section-heading ()
  "Marking moves down, the way dired does.  The line below the last
directory is a heading, and stopping there would leave the next `m\=' with
nothing to mark."
  (org-upwell-test--with-dir
    (let* ((sub (expand-file-name "acme" dir))
           (sheet (expand-file-name "quote.xlsx" dir))
           (file (org-upwell-test--write-journal
                  "* NEXT Task\n:PROPERTIES:\n:ID: T1\n:END:\n"))
           (mk (org-upwell-test--heading-marker file)))
      (make-directory sub t)
      (write-region "x" nil sheet)
      (dolist (p (list sheet sub))
        (org-upwell-claim (org-upwell-save (list :path p)) "T1" 'confirmed))
      (org-upwell--bench-draw (org-upwell-domain mk))
      (with-current-buffer "*org-upwell*"
        (goto-char (point-min))
        (should (search-forward "acme" nil t))
        (beginning-of-line)
        (org-upwell-bench-toggle-mark)
        ;; the only row below it is in the other section
        (should (org-upwell--bench-item-at-point))
        (should (equal "quote.xlsx"
                       (plist-get (org-upwell--bench-item-at-point) :name)))))))

(ert-deftest org-upwell-test-a-local-copy-is-marked-and-put-under-it ()
  "Opening a document on SharePoint and downloading it leaves two things,
and they stay two things.  What is worth saying is that they are the same
document."
  (org-upwell-test--with-dir
    (let* ((local (expand-file-name "vendor comparison.pdf" dir))
           (file (org-upwell-test--write-journal
                  "* NEXT Task\n:PROPERTIES:\n:ID: T1\n:END:\n* NEXT Other\n:PROPERTIES:\n:ID: T2\n:END:\n"))
           (mk (org-upwell-test--heading-marker file)))
      (write-region "x" nil local)
      (org-upwell-claim (org-upwell-save
                         (list :url "https://example.com/x/vendor comparison.pdf"
                               :name "vendor comparison"))
                        "T1" 'confirmed)
      (org-upwell-claim (org-upwell-save (list :path local)) "T1" 'confirmed)
      ;; a second local file of the same name is not the original of anything:
      ;; two downloads of one document are two copies, not a copy of a copy
      (let ((other (expand-file-name "old/vendor comparison.pdf" dir)))
        (make-directory (file-name-directory other) t)
        (write-region "x" nil other)
        (org-upwell-claim (org-upwell-save (list :path other)) "T1" 'confirmed))
      (org-upwell--bench-draw (org-upwell-domain mk))
      (with-current-buffer "*org-upwell*"
        (let* ((text (substring-no-properties (buffer-string)))
               (lines (split-string text "\n")))
          (should (seq-find (lambda (l) (and (string-search "vendor comparison.pdf" l)
                                             (string-suffix-p "copy" l)))
                            lines))
          ;; the URL is the original and is not marked; both local files are
          ;; copies of it, and sit under it
          (let ((orig (seq-position lines nil
                                    (lambda (l _)
                                      (string-match-p "pdf +vendor comparison  " l)))))
            (should orig)
            (should-not (string-suffix-p "copy" (nth orig lines)))
            (should (string-suffix-p "copy" (nth (+ 1 orig) lines)))
            (should (string-suffix-p "copy" (nth (+ 2 orig) lines)))))))))

(ert-deftest org-upwell-test-two-downloads-are-not-copies-of-each-other ()
  "A copy is a copy of something that is not on this machine.  Two
downloads of one document are two copies; neither is the original, and a
listing that made one of them the original of the other would put a row
under a row that is no more the document than it is."
  ;; named the way `org-upwell-save' names them, or the comparison has
  ;; nothing to compare and the test passes for the wrong reason
  (let* ((url (list :url "https://x/vendor" :name "vendor"))
         (a (list :path "/a/vendor.pdf" :name "vendor.pdf"))
         (b (list :path "/b/vendor.pdf" :name "vendor.pdf")))
    ;; with nothing but local files, nothing is a copy
    (should-not (org-upwell--copy-of a (list a b)))
    (should-not (org-upwell--copy-of b (list a b)))
    ;; the URL is never a copy, whatever else is there
    (should-not (org-upwell--copy-of url (list url a b)))
    ;; and both local ones are copies of it
    (should (eq url (org-upwell--copy-of a (list url a b))))
    (should (eq url (org-upwell--copy-of b (list url a b))))))

(defun org-upwell-test--pick-run (needle)
  "Return a `completing-read' stand-in choosing the run matching NEEDLE once.

Once, and then stopping: the command asks again after each run, because
taking one off the names changes what the rest of them share."
  (let ((done nil))
    (lambda (_prompt coll &rest _)
      (if done
          ""
        (setq done t)
        (or (seq-find (lambda (l) (string-match-p needle l))
                      (all-completions "" coll))
            (error "no %s run was offered" needle))))))

(ert-deftest org-upwell-test-tidy-offers-only-what-many-names-share ()
  "Two names sharing an opening is a coincidence; a dozen sharing one is the
site putting its own name on every page it serves."
  (let ((org-upwell-tidy-threshold 3))
    (let ((found (org-upwell--tidy-affixes
                  '("社内ポータル - 規定集" "社内ポータル - 出張申請"
                    "社内ポータル - 経費"
                    "PowerPoint - 提案書" "PowerPoint - 議事録"
                    "見積比較"))))
      (should (equal '("社内ポータル - ") (mapcar #'car found)))
      (should (eq 'head (cadr (car found))))
      (should (= 3 (cddr (car found)))))
    ;; and the same at the other end
    (let ((found (org-upwell--tidy-affixes
                  '("規定集 - 社内ポータル" "出張申請 - 社内ポータル"
                    "経費 - 社内ポータル" "見積比較"))))
      (should (equal '(" - 社内ポータル") (mapcar #'car found)))
      (should (eq 'tail (cadr (car found)))))))

(ert-deftest org-upwell-test-a-run-is-not-cut-at-a-separator ()
  "Stopping the run at the first separator found the shortest thing worth
calling shared and stopped looking.  What a store full of one intranet\='s
pages shares is longer than that -- often several words."
  (let ((org-upwell-tidy-threshold 3)
        (org-upwell-tidy-minimum 3))
    ;; the separator falls in the middle of what is really shared
    (should (equal '("社内ポータル - 経費精算 - ")
                   (mapcar #'car
                           (org-upwell--tidy-affixes
                            '("社内ポータル - 経費精算 - 申請"
                              "社内ポータル - 経費精算 - 承認"
                              "社内ポータル - 経費精算 - 明細"
                              "見積比較")))))
    ;; and at the other end
    (should (equal '(" - 社内ポータル - 2026")
                   (mapcar #'car
                           (org-upwell--tidy-affixes
                            '("規定集 - 社内ポータル - 2026"
                              "出張申請 - 社内ポータル - 2026"
                              "経費 - 社内ポータル - 2026"
                              "見積比較")))))
    ;; and where there is no separator to stop at
    (should (equal '("AcmeProjectPlan")
                   (mapcar #'car
                           (org-upwell--tidy-affixes
                            '("AcmeProjectPlanA" "AcmeProjectPlanB"
                              "AcmeProjectPlanC" "Other")))))))

(ert-deftest org-upwell-test-a-run-is-offered-at-its-full-length ()
  "A candidate is the point where two names diverge, so it is as long as
they agree.  Offering its shorter prefixes as well would be one answer
repeated at every length, and they are not offered: a shorter run is where
some other pair diverged, and is therefore shared by more names than this
one -- never by the same."
  (let ((org-upwell-tidy-threshold 2)
        (org-upwell-tidy-minimum 3))
    (should (equal '("AcmeProject")
                   (mapcar #'car
                           (org-upwell--tidy-affixes
                            '("AcmeProjectA" "AcmeProjectB")))))))

(ert-deftest org-upwell-test-the-candidate-is-the-run-itself ()
  "A line describing the run has words in it, and a completion that can
return a word rather than the whole candidate hands back \"end\" and nothing
to look up.  What is offered is the text that will be taken off the names."
  (let* ((org-upwell-tidy-threshold 3)
         (found (org-upwell--tidy-affixes
                 '("規定集 - 社内ポータル" "出張申請 - 社内ポータル"
                   "経費 - 社内ポータル" "見積比較")))
         (table (org-upwell-tidy--table found))
         (keys (mapcar #'car table)))
    (should (member " - 社内ポータル" keys))
    ;; nothing about the label is in what is returned
    (dolist (k keys)
      (should-not (string-match-p "start\\|end\\|[0-9]" k)))
    ;; and the key finds its entry
    (should (equal " - 社内ポータル"
                   (car (cdr (assoc " - 社内ポータル" table)))))))

(ert-deftest org-upwell-test-the-count-is-shown-and-not-returned ()
  "An annotation is shown and not returned, so the count and the end it
sits at can be read without becoming part of what the reader picks."
  (let* ((org-upwell-tidy-threshold 3)
         (found (org-upwell--tidy-affixes
                 '("社内ポータル - 規定集" "社内ポータル - 出張申請"
                   "社内ポータル - 経費")))
         (table (org-upwell-tidy--table found))
         (annotate (org-upwell-tidy--annotation table))
         (key (car (car table))))
    (let ((note (substring-no-properties (funcall annotate key))))
      (should (string-match-p "at the start" note))
      (should (string-match-p "3 names" note)))
    ;; the collection offers the bare keys, and keeps the order given
    (let ((coll (org-upwell-tidy--collection table)))
      (should (equal (mapcar #'car table) (all-completions "" coll)))
      (should (eq 'identity
                  (cdr (assq 'display-sort-function
                             (cdr (funcall coll "" nil 'metadata)))))))))

(ert-deftest org-upwell-test-one-run-at-both-ends-is-two-candidates ()
  "Two candidates cannot be one string, and the entry behind the key still
carries the real run."
  (let* ((found '(("2026" head . 3) ("2026" tail . 3)))
         (table (org-upwell-tidy--table found))
         (keys (mapcar #'car table)))
    (should (= 2 (length (seq-uniq keys))))
    ;; both still point at the run they are about
    (dolist (entry table)
      (should (equal "2026" (car (cdr entry)))))))

(ert-deftest org-upwell-test-the-runs-are-asked-again-after-each-one ()
  "Taking a run off the names changes the names, so what the rest of them
share is a different question.  A list chosen in one go stops being true
after its first item."
  (org-upwell-test--with-dir
    (let ((org-upwell-tidy-threshold 3)
          (org-upwell-tidy--last nil)
          (round 0)
          offers)
      (dolist (n '("報告書 12 月次" "報告書 12 週次" "報告書 12 日次"
                   "報告書 7 月次" "報告書 7 週次" "報告書 7 日次"))
        (org-upwell-save (list :name n :url (concat "https://x/" n))))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_p coll &rest _)
                   (setq round (1+ round))
                   (let ((offered (all-completions "" coll)))
                     (push offered offers)
                     ;; take the first run twice, then stop
                     (if (> round 2) "" (car offered))))))
        (org-upwell-tidy-names))
      (setq offers (nreverse offers))
      ;; the first round offers the run shared by all six
      (should (equal "報告書 " (car (nth 0 offers))))
      ;; the second is asked of the names the first one left
      (should (member "12 " (nth 1 offers)))
      (should-not (member "報告書 " (nth 1 offers)))
      ;; and it stops when nothing is left that is worth offering: what the
      ;; six names still share is "7 ", which is shorter than
      ;; `org-upwell-tidy-minimum\'
      (should (= 2 round))
      (should (member "7 月次" (mapcar (lambda (m) (plist-get m :name))
                                       (org-upwell-items)))))))

(ert-deftest org-upwell-test-answering-with-nothing-strips-nothing ()
  "RET on an empty answer is how the reader says they are done, and a
command that is done has not quietly done something first."
  (org-upwell-test--with-dir
    (let ((org-upwell-tidy-threshold 3)
          (org-upwell-tidy--last nil)
          (asked 0))
      (dolist (n '("社内ポータル - 規定集" "社内ポータル - 出張申請"
                   "社内ポータル - 経費"))
        (org-upwell-save (list :name n :url (concat "https://x/" n))))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) (setq asked (1+ asked)) "")))
        (org-upwell-tidy-names))
      (should (= 1 asked))
      (should-not org-upwell-tidy--last)
      (should (equal '("社内ポータル - 出張申請" "社内ポータル - 経費"
                       "社内ポータル - 規定集")
                     (sort (mapcar (lambda (m) (plist-get m :name))
                                   (org-upwell-items))
                           #'string<))))))

(ert-deftest org-upwell-test-a-run-with-a-space-survives-being-chosen ()
  "A run has spaces in it -- that is most of what makes it a run and not a
word -- and asking for several at once put those spaces where the frontend
reads word boundaries, so what came back was a fragment."
  (org-upwell-test--with-dir
    (let ((org-upwell-tidy-threshold 3)
          (org-upwell-tidy--last nil))
      (dolist (n '("社内ポータル - 規定集" "社内ポータル - 出張申請"
                   "社内ポータル - 経費"))
        (org-upwell-save (list :name n :url (concat "https://x/" n))))
      (cl-letf (((symbol-function 'completing-read)
                 (org-upwell-test--pick-run "社内ポータル")))
        (org-upwell-tidy-names))
      ;; the whole run went, spaces and all
      (should (equal '("出張申請" "経費" "規定集")
                     (sort (mapcar (lambda (m) (plist-get m :name))
                                   (org-upwell-items))
                           #'string<))))))

(ert-deftest org-upwell-test-a-choice-that-matches-nothing-says-so ()
  "Formatting the label a second time and matching on it meant that any
difference between the two selected nothing and reported it as nothing to
do.  Whatever else happens, a choice nobody can find is not silence."
  (org-upwell-test--with-dir
    (let ((org-upwell-tidy-threshold 3)
          (org-upwell-tidy--last nil))
      (dolist (name '("社内ポータル - 規定集" "社内ポータル - 出張申請"
                      "社内ポータル - 経費"))
        (org-upwell-save (list :name name :url (concat "https://x/" name))))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) "something nobody offered")))
        (should-error (org-upwell-tidy-names) :type 'user-error)))))

(ert-deftest org-upwell-test-tidy-strips-only-what-was-chosen ()
  "Offered rather than stripped: losing real words is worse than keeping a
few noisy ones."
  (org-upwell-test--with-dir
    (let ((org-upwell-tidy-threshold 3))
      (dolist (name '("社内ポータル - 規定集" "社内ポータル - 出張申請"
                      "社内ポータル - 経費" "見積比較 - 社内用"))
        (org-upwell-save (list :name name :url (concat "https://x/" name))))
      (cl-letf (((symbol-function 'completing-read)
                 (org-upwell-test--pick-run "社内ポータル")))
        (org-upwell-tidy-names))
      (let ((names (sort (mapcar (lambda (m) (plist-get m :name))
                                 (org-upwell-items))
                         #'string<)))
        (should (member "規定集" names))
        (should (member "出張申請" names))
        (should (member "経費" names))
        ;; not chosen, not touched
        (should (member "見積比較 - 社内用" names))))))

(ert-deftest org-upwell-test-a-tidy-can-be-put-back ()
  "Nothing is learned and nothing is stored, so the only lasting effect is
the names -- which makes putting them back the whole of \"correcting the
result\".  The moment it matters is the look at the bench straight after."
  (org-upwell-test--with-dir
    (let ((org-upwell-tidy-threshold 3)
          (org-upwell-tidy--last nil))
      (dolist (name '("社内ポータル - 規定集" "社内ポータル - 出張申請"
                      "社内ポータル - 経費" "見積比較 - 社内用"))
        (org-upwell-save (list :name name :url (concat "https://x/" name))))
      (cl-letf (((symbol-function 'completing-read)
                 (org-upwell-test--pick-run "社内ポータル")))
        (org-upwell-tidy-names))
      (should (member "規定集" (mapcar (lambda (m) (plist-get m :name))
                                       (org-upwell-items))))
      ;; the prefix argument puts back exactly what was changed
      (should (= 3 (org-upwell-tidy-names t)))
      (let ((names (mapcar (lambda (m) (plist-get m :name))
                           (org-upwell-items))))
        (should (member "社内ポータル - 規定集" names))
        (should (member "社内ポータル - 出張申請" names))
        (should (member "社内ポータル - 経費" names))
        (should (member "見積比較 - 社内用" names))
        (should-not (member "規定集" names)))
      ;; and there is nothing left to put back twice
      (should-error (org-upwell-tidy-names t) :type 'user-error))))

(ert-deftest org-upwell-test-a-tidy-hands-back-the-rule ()
  "The durable thing this command produces is the regexp that strips the
same run from every future sighting.  Announced per affix inside the loop,
it was erased by the next iteration and then by the closing count -- so it
has to be said once, at the end."
  (org-upwell-test--with-dir
    (let ((org-upwell-tidy-threshold 3)
          (org-upwell-tidy--last nil)
          calls)
      (dolist (name '("社内ポータル - 規定集" "社内ポータル - 出張申請"
                      "社内ポータル - 経費"))
        (org-upwell-save (list :name name :url (concat "https://x/" name))))
      (cl-letf (((symbol-function 'completing-read)
                 (org-upwell-test--pick-run "社内ポータル"))
                ((symbol-function 'message)
                 (lambda (fmt &rest args)
                   (push (and fmt (apply #'format fmt args)) calls))))
        (org-upwell-tidy-names))
      ;; The *last* message, because that is the one still on screen.  Saving
      ;; the store calls `(message nil)', which clears the echo area, so a
      ;; message said from inside `org-upwell-with-store' is erased the moment
      ;; the macro returns.
      (let ((said (car calls)))
        (should said)
        (should (string-match-p "org-upwell-title-noise" said))
        (should (string-match-p (regexp-quote "\\\\`社内ポータル") said))
        ;; and the way back is named where it is needed
        (should (string-match-p "puts them back" said))))))

(ert-deftest org-upwell-test-a-pinned-title-is-stripped-like-a-sighting ()
  "A URL caught from a browser carries the browser\='s name in its title, and
identity is exact: a name that differs from the one a sighting would have
written makes one document into two rows that never meet."
  (org-upwell-test--with-dir
    (let ((m (org-upwell-pin-url "https://example.com/a"
                                 "Vendor day deck - Microsoft Edge")))
      (should (equal "Vendor day deck" (plist-get m :name))))))

(ert-deftest org-upwell-test-tidy-is-on-a-key-in-both-listings ()
  "A name carrying the intranet\='s own name is wrong on whichever listing it
is read from, so it is the same key on both."
  (should (eq 'org-upwell-tidy-names
              (lookup-key org-upwell-bench-mode-map (kbd "N"))))
  (should (eq 'org-upwell-tidy-names
              (lookup-key org-upwell-matrix-mode-map (kbd "N"))))
  (dolist (registry (list org-upwell-bench-commands
                          org-upwell-matrix-commands))
    (should (assq 'org-upwell-tidy-names registry))))

;;;; Where the work is done

(ert-deftest org-upwell-test-the-work-is-where-it-was-said-to-be ()
  "Marked wins over guessed, and which way the answer came is part of the
answer -- a heading whose downloads have piled up guesses the download
directory, and whatever asks has to be able to say so."
  (org-upwell-test--with-dir
    (let* ((acme (expand-file-name "project/acme" dir))
           (down (expand-file-name "Downloads" dir))
           (file (org-upwell-test--write-journal
                  "* NEXT Task\n:PROPERTIES:\n:ID: T1\n:END:\n"))
           (mk (org-upwell-test--heading-marker file)))
      (make-directory acme t)
      (make-directory down t)
      ;; nothing to go on
      (should-not (org-upwell-working-directory (org-upwell-domain mk)))
      ;; two files in acme, three in Downloads: the count decides
      (dolist (spec (list (cons acme "a.txt") (cons acme "b.txt")
                          (cons down "c.txt") (cons down "d.txt")
                          (cons down "e.txt")))
        (let ((p (expand-file-name (cdr spec) (car spec))))
          (write-region "x" nil p)
          (org-upwell-claim (org-upwell-save (list :path p)) "T1" 'confirmed)))
      (should (equal (cons down 'guessed)
                     (org-upwell-working-directory (org-upwell-domain mk))))
      ;; said out loud, and the count stops mattering
      (org-with-point-at mk
        (org-entry-put (point) "UPWELL_DIR" acme))
      (should (equal (cons acme 'marked)
                     (org-upwell-working-directory (org-upwell-domain mk)))))))

(ert-deftest org-upwell-test-the-place-is-inherited ()
  "Written on a project, it answers for every task under it.  That is the
whole reason it lives on the heading rather than in the store."
  (org-upwell-test--with-dir
    (let* ((acme (expand-file-name "project/acme" dir))
           (file (org-upwell-test--write-journal
                  (concat "* Project\n:PROPERTIES:\n:ID: P\n:UPWELL_DIR: "
                          acme "\n:END:\n"
                          "** NEXT Task\n:PROPERTIES:\n:ID: T1\n:END:\n"))))
      (make-directory acme t)
      (should (equal (cons acme 'marked)
                     (org-upwell-working-directory
                      (org-upwell-domain
                       (org-upwell-test--marker-at-id file "T1"))))))))

(ert-deftest org-upwell-test-work-here-needs-a-directory ()
  "It writes where the work is done.  A file is not a where."
  (org-upwell-test--with-dir
    (let* ((sub (expand-file-name "acme" dir))
           (sheet (expand-file-name "quote.csv" dir))
           (file (org-upwell-test--write-journal
                  "* NEXT Task\n:PROPERTIES:\n:ID: T1\n:END:\n"))
           (mk (org-upwell-test--heading-marker file)))
      (make-directory sub t)
      (write-region "x" nil sheet)
      (dolist (p (list sub sheet))
        (org-upwell-claim (org-upwell-save (list :path p)) "T1" 'confirmed))
      (org-upwell--bench-draw (org-upwell-domain mk))
      (with-current-buffer "*org-upwell*"
        (goto-char (point-min))
        (should (search-forward "quote.csv" nil t))
        (beginning-of-line)
        ;; a file row says nothing about a directory, and nothing is written
        (cl-letf (((symbol-function 'read-directory-name)
                   (lambda (&rest _) (user-error "asked")))
                  ((symbol-function 'org-upwell--open-path-emacs) #'ignore))
          (should-error (org-upwell-work-directory) :type 'user-error))
        ;; guessed, not written: nothing was settled by that keystroke
        (should (eq 'guessed (cdr (org-upwell-working-directory
                                   (org-upwell-domain mk)))))
        (goto-char (point-min))
        (should (search-forward "acme" nil t))
        (beginning-of-line)
        (cl-letf (((symbol-function 'org-upwell--open-path-emacs) #'ignore))
          (org-upwell-work-directory)))
      (should (equal (cons sub 'marked)
                     (org-upwell-working-directory (org-upwell-domain mk)))))))

(ert-deftest org-upwell-test-a-move-never-writes-over-anything ()
  "The one thing this package does to a file rather than about it.  A name
already taken at the far end is a different document with the same name,
and choosing which of them survives is not a thing a listing gets to do."
  (org-upwell-test--with-dir
    (let* ((acme (expand-file-name "acme" dir))
           (down (expand-file-name "Downloads" dir))
           (from (expand-file-name "quote.csv" down))
           (file (org-upwell-test--write-journal
                  "* NEXT Task\n:PROPERTIES:\n:ID: T1\n:END:\n"))
           (mk (org-upwell-test--heading-marker file)))
      (make-directory acme t)
      (make-directory down t)
      (write-region "from" nil from)
      (write-region "already here" nil (expand-file-name "quote.csv" acme))
      (org-with-point-at mk (org-entry-put (point) "UPWELL_DIR" acme))
      (org-upwell-claim (org-upwell-save (list :path from)) "T1" 'confirmed)
      (org-upwell--bench-draw (org-upwell-domain mk))
      (with-current-buffer "*org-upwell*"
        (goto-char (point-min))
        (should (search-forward "quote.csv" nil t))
        (beginning-of-line)
        (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
          (should-error (org-upwell-bench-move-here) :type 'user-error)))
      ;; both are still there, and neither was touched
      (should (equal "from" (with-temp-buffer (insert-file-contents from)
                                              (buffer-string))))
      (should (equal "already here"
                     (with-temp-buffer
                       (insert-file-contents (expand-file-name "quote.csv" acme))
                       (buffer-string)))))))

(ert-deftest org-upwell-test-a-move-takes-the-record-with-it ()
  "Moved, and the store follows -- or the next resolve calls it stale and
goes looking for it."
  (org-upwell-test--with-dir
    (let* ((acme (expand-file-name "acme" dir))
           (down (expand-file-name "Downloads" dir))
           (from (expand-file-name "quote.csv" down))
           (to (expand-file-name "quote.csv" acme))
           (file (org-upwell-test--write-journal
                  "* NEXT Task\n:PROPERTIES:\n:ID: T1\n:END:\n"))
           (mk (org-upwell-test--heading-marker file))
           (asked nil))
      (make-directory acme t)
      (make-directory down t)
      (write-region "x" nil from)
      (org-with-point-at mk (org-entry-put (point) "UPWELL_DIR" acme))
      (org-upwell-claim (org-upwell-save (list :path from)) "T1" 'confirmed)
      (org-upwell--bench-draw (org-upwell-domain mk))
      (with-current-buffer "*org-upwell*"
        (goto-char (point-min))
        (should (search-forward "quote.csv" nil t))
        (beginning-of-line)
        (cl-letf (((symbol-function 'y-or-n-p)
                   (lambda (prompt) (setq asked prompt) t)))
          (org-upwell-bench-move-here)))
      (should asked)
      ;; asked before doing it, and did not call a marked place a guess
      (should-not (string-search "guessed" asked))
      (should (file-exists-p to))
      (should-not (file-exists-p from))
      (let ((m (org-upwell-find :path to)))
        (should m)
        (should (equal (list :kind 'path :value to) (org-upwell-resolve m)))))))

(ert-deftest org-upwell-test-a-move-with-nowhere-to-go-moves-nothing ()
  "No marked place, and nothing to guess from but the file itself -- which
would guess the directory it is already in."
  (org-upwell-test--with-dir
    (let* ((from (expand-file-name "quote.csv" dir))
           (file (org-upwell-test--write-journal
                  "* NEXT Task\n:PROPERTIES:\n:ID: T1\n:END:\n"))
           (mk (org-upwell-test--heading-marker file)))
      (write-region "x" nil from)
      (org-upwell-claim (org-upwell-save (list :path from)) "T1" 'confirmed)
      (org-upwell--bench-draw (org-upwell-domain mk))
      (with-current-buffer "*org-upwell*"
        (goto-char (point-min))
        (should (search-forward "quote.csv" nil t))
        (beginning-of-line)
        (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
          (should-error (org-upwell-bench-move-here) :type 'user-error)))
      (should (file-exists-p from)))))

;;;; The family, as a grid

(defun org-upwell-test--family ()
  "Write a project with three tasks and one sub-task.  Return the file."
  (org-upwell-test--write-journal
   (concat "* Project\n:PROPERTIES:\n:ID: P\n:END:\n"
           "** NEXT First\n:PROPERTIES:\n:ID: A\n:END:\n"
           "*** NEXT Under first\n:PROPERTIES:\n:ID: A1\n:END:\n"
           "** NEXT Second\n:PROPERTIES:\n:ID: B\n:END:\n"
           "* Elsewhere\n:PROPERTIES:\n:ID: X\n:END:\n")))

(defun org-upwell-test--claim-to (spec ids status)
  "Save SPEC and claim it to each of IDS at STATUS.  Return the record.

Threaded, because the claims written are the ones on the item handed in:
claiming the same thing twice from the same plist drops the first."
  (let ((m (org-upwell-save spec)))
    (dolist (id ids m)
      (setq m (org-upwell-claim m id status)))))

(ert-deftest org-upwell-test-the-family-is-the-parent-not-the-heading ()
  "Standing on a leaf and asking about its own subtree gives one column,
which is a list.  The question is what it was continued from."
  (org-upwell-test--with-dir
    (let ((file (org-upwell-test--family)))
      (should (equal '("Project" "NEXT First" "NEXT Under first" "NEXT Second")
                     (mapcar (lambda (c) (nth 2 c))
                             (org-upwell-matrix--headings
                              (org-upwell-matrix--root
                               (org-upwell-test--marker-at-id file "B"))))))
      ;; on a top-level heading there is no parent, so it is its own family
      (should (equal '("Project" "NEXT First" "NEXT Under first" "NEXT Second")
                     (mapcar (lambda (c) (nth 2 c))
                             (org-upwell-matrix--headings
                              (org-upwell-matrix--root
                               (org-upwell-test--marker-at-id file "P")))))))))

(ert-deftest org-upwell-test-a-cell-says-what-the-claim-is ()
  "One mark is an answer somebody gave, the other a proposal nobody has
looked at, and a refusal is not a claim on the heading at all.

Read through `org-upwell-matrix-glyphs\=' rather than spelled out, because
what the marks are is a decision that has already been made once for the
wrong reason -- they have to be one column wide in anybody\='s Emacs."
  (org-upwell-test--with-dir
    (let ((file (org-upwell-test--family)))
      (org-upwell-test--claim-to (list :url "https://x/a" :name "kept")
                                 '("A") 'confirmed)
      (org-upwell-test--claim-to (list :url "https://x/b" :name "proposed")
                                 '("B") 'provisional)
      (org-upwell-reject (org-upwell-test--claim-to
                          (list :url "https://x/c" :name "refused")
                          '("A") 'confirmed)
                         "B")
      (org-upwell-matrix (org-upwell-test--marker-at-id file "B"))
      (with-current-buffer org-upwell-matrix-buffer
        (let* ((text (substring-no-properties (buffer-string)))
               (yes (cdr (assq 'confirmed org-upwell-matrix-glyphs)))
               (maybe (cdr (assq 'provisional org-upwell-matrix-glyphs)))
               (grid (lambda (name)
                       ;; the marks, in order, on the row named NAME
                       (let ((line (car (seq-filter
                                         (lambda (l)
                                           (string-search (concat "  " name) l))
                                         (split-string text "\n")))))
                         (should line)
                         (substring line org-upwell-matrix-grid-column
                                    (+ org-upwell-matrix-grid-column 7))))))
          ;; columns are 1 Project, 2 First, 3 Under first, 4 Second
          (should (equal (concat "  " yes "    ") (funcall grid "kept")))
          (should (equal (concat "      " maybe) (funcall grid "proposed")))
          ;; refused on B, kept on A: one mark, and not under Second
          (should (equal (concat "  " yes "    ") (funcall grid "refused"))))))))

(ert-deftest org-upwell-test-unlinking-a-cell-leaves-the-other-columns ()
  "What is wrong in a family is one heading holding something, not the
thing being wrong."
  (org-upwell-test--with-dir
    (let ((file (org-upwell-test--family)))
      (org-upwell-test--claim-to (list :url "https://x/a" :name "shared")
                                 '("A" "B") 'confirmed)
      (org-upwell-matrix (org-upwell-test--marker-at-id file "B"))
      (with-current-buffer org-upwell-matrix-buffer
        (goto-char (point-min))
        (should (search-forward "shared" nil t))
        (beginning-of-line)
        ;; onto the grid, column 4 (Second)
        (move-to-column (+ org-upwell-matrix-grid-column 6))
        (should (equal "NEXT Second" (nth 2 (org-upwell-matrix--grid-column))))
        (org-upwell-matrix-unlink))
      (let ((m (org-upwell-find :name "shared")))
        (should (eq 'confirmed (org-upwell-claim-status (plist-get m :claims) "A")))
        (should-not (org-upwell-claim-status (plist-get m :claims) "B"))))))

(ert-deftest org-upwell-test-a-column-can-be-copied-onto-another ()
  "The move that made this buffer necessary, and the one that makes a mess
of it, asked the way a grid makes natural."
  (org-upwell-test--with-dir
    (let ((file (org-upwell-test--family)))
      (org-upwell-test--claim-to (list :url "https://x/a" :name "one")
                                 '("A") 'confirmed)
      (org-upwell-test--claim-to (list :url "https://x/b" :name "two")
                                 '("A") 'confirmed)
      (org-upwell-matrix (org-upwell-test--marker-at-id file "B"))
      (with-current-buffer org-upwell-matrix-buffer
        (goto-char (point-min))
        (should (search-forward "one" nil t))
        (beginning-of-line)
        ;; standing on column 2 (First), copy onto column 4 (Second)
        (move-to-column (+ org-upwell-matrix-grid-column 2))
        (should (equal "NEXT First" (nth 2 (org-upwell-matrix--grid-column))))
        (org-upwell-matrix-copy-column 4))
      (dolist (name '("one" "two"))
        (should (eq 'provisional
                    (org-upwell-claim-status
                     (plist-get (org-upwell-find :name name) :claims) "B")))))))

(ert-deftest org-upwell-test-every-mark-is-one-column-wide ()
  "A grid whose columns move depending on whose Emacs draws it is not a
grid.  `×\=' and `·\=' are East Asian Ambiguous -- in a CJK locale Emacs counts
the first as two columns and the second as one, so a row of them does not
even line up with itself."
  ;; `set-language-environment' is not buffer-local -- it swaps the session's
  ;; `char-width-table' -- so it is put back, or every width assertion after
  ;; this one is measuring a different Emacs.
  (let* ((was current-language-environment)
         (cjk (unwind-protect
                  (progn
                    (set-language-environment "Japanese")
                    (mapcar #'char-width
                            (mapcar #'string-to-char
                                    (mapcar #'cdr org-upwell-matrix-glyphs))))
                (set-language-environment was))))
    (should (equal '(1 1) cjk))
    (should (equal '(1 1)
                   (mapcar (lambda (g) (string-width (cdr g)))
                           org-upwell-matrix-glyphs)))))

(ert-deftest org-upwell-test-the-grid-says-what-its-marks-mean ()
  "Read twice a month, and a mark nobody can name is a mark nobody reads."
  (org-upwell-test--with-dir
    (let ((file (org-upwell-test--family)))
      (org-upwell-test--claim-to (list :url "https://x/a" :name "a") '("A")
                                 'confirmed)
      (org-upwell-matrix (org-upwell-test--marker-at-id file "B"))
      (with-current-buffer org-upwell-matrix-buffer
        (let ((text (substring-no-properties (buffer-string))))
          (should (string-match-p
                   (concat (regexp-quote (cdr (assq 'confirmed
                                                    org-upwell-matrix-glyphs)))
                           " kept here")
                   text))
          (should (string-match-p
                   (concat (regexp-quote (cdr (assq 'provisional
                                                    org-upwell-matrix-glyphs)))
                           " provisional")
                   text))
          ;; One status, one word.  The bench says "provisional"; a grid that
          ;; said "proposed" for the same thing read as a third status.
          (should-not (string-match-p "proposed" text)))))))

(ert-deftest org-upwell-test-the-grid-opens-on-a-cell ()
  "Every command on this buffer wants a cell, so opening anywhere else
leaves all of them answering \"not on the grid\", which is true and
useless."
  (org-upwell-test--with-dir
    (let ((file (org-upwell-test--family)))
      (org-upwell-test--claim-to (list :url "https://x/a" :name "a") '("A")
                                 'confirmed)
      (org-upwell-matrix (org-upwell-test--marker-at-id file "B"))
      (with-current-buffer org-upwell-matrix-buffer
        (should (org-upwell-matrix--item-at-point))
        (should (equal 0 (org-upwell-matrix--grid-index)))
        ;; and a cell command works without moving first
        (should (org-upwell-matrix--cell))))))

(ert-deftest org-upwell-test-the-grid-is-walked-by-cell ()
  "A row of marks two columns apart is not something to find by counting,
and the ends have to hold: walking off either one would put the cursor
where no cell command can be used."
  (org-upwell-test--with-dir
    (let ((file (org-upwell-test--family)))
      (org-upwell-test--claim-to (list :url "https://x/a" :name "a") '("A")
                                 'confirmed)
      (org-upwell-matrix (org-upwell-test--marker-at-id file "B"))
      (with-current-buffer org-upwell-matrix-buffer
        (let ((last (1- (length org-upwell-matrix--columns))))
          (org-upwell-matrix-forward-column)
          (should (equal 1 (org-upwell-matrix--grid-index)))
          (should (equal "NEXT First" (nth 2 (org-upwell-matrix--grid-column))))
          (org-upwell-matrix-backward-column)
          (should (equal 0 (org-upwell-matrix--grid-index)))
          ;; clamped at both ends
          (org-upwell-matrix-backward-column)
          (should (equal 0 (org-upwell-matrix--grid-index)))
          (org-upwell-matrix-forward-column 99)
          (should (equal last (org-upwell-matrix--grid-index)))
          (org-upwell-matrix-forward-column)
          (should (equal last (org-upwell-matrix--grid-index))))))))

(ert-deftest org-upwell-test-changing-row-keeps-the-column ()
  "Reading a grid is holding a row and a column at once; a row move that
drops the column makes the second one impossible."
  (org-upwell-test--with-dir
    (let ((file (org-upwell-test--family)))
      (org-upwell-test--claim-to (list :url "https://x/a" :name "aaa") '("A")
                                 'confirmed)
      (org-upwell-test--claim-to (list :url "https://x/b" :name "bbb") '("A")
                                 'confirmed)
      (org-upwell-matrix (org-upwell-test--marker-at-id file "B"))
      (with-current-buffer org-upwell-matrix-buffer
        (org-upwell-matrix-forward-column 2)
        (let ((first (plist-get (org-upwell-matrix--item-at-point) :name)))
          (org-upwell-matrix-next-row)
          (should (equal 2 (org-upwell-matrix--grid-index)))
          (should-not (equal first (plist-get (org-upwell-matrix--item-at-point)
                                              :name)))
          ;; and it stops at the last row rather than walking into the legend
          (org-upwell-matrix-next-row 99)
          (should (org-upwell-matrix--item-at-point))
          (should (equal 2 (org-upwell-matrix--grid-index)))
          (org-upwell-matrix-previous-row 99)
          (should (equal first (plist-get (org-upwell-matrix--item-at-point)
                                          :name))))))))

(ert-deftest org-upwell-test-keeping-fills-an-empty-cell ()
  "`c' answers a proposal and makes a link where there was none, because
both are the same act: saying this belongs here."
  (org-upwell-test--with-dir
    (let ((file (org-upwell-test--family)))
      (org-upwell-test--claim-to (list :url "https://x/a" :name "a")
                                 '("A") 'provisional)
      (org-upwell-matrix (org-upwell-test--marker-at-id file "B"))
      (with-current-buffer org-upwell-matrix-buffer
        ;; the provisional cell (column 2, First) becomes an answer
        (org-upwell-matrix-forward-column 1)
        (should (eq 'provisional
                    (org-upwell-matrix--status
                     (org-upwell-matrix--item-at-point)
                     (org-upwell-matrix--grid-column))))
        (org-upwell-matrix-keep)
        ;; the empty cell (column 4, Second) becomes an answer too
        (org-upwell-matrix-forward-column 2)
        (should-not (org-upwell-matrix--status
                     (org-upwell-matrix--item-at-point)
                     (org-upwell-matrix--grid-column)))
        (org-upwell-matrix-keep))
      (let ((m (org-upwell-find :name "a")))
        (should (eq 'confirmed (org-upwell-claim-status (plist-get m :claims) "A")))
        (should (eq 'confirmed (org-upwell-claim-status (plist-get m :claims) "B")))))))

(ert-deftest org-upwell-test-something-no-column-holds-can-be-brought-in ()
  "The file that belongs on this task but was filed under last month\='s is
exactly the one the grid cannot draw, because no column holds it.  A
picture of a family with no way in is a picture you cannot act on."
  (org-upwell-test--with-dir
    (let ((file (org-upwell-test--family)))
      (org-upwell-test--claim-to (list :url "https://x/a" :name "here")
                                 '("A") 'confirmed)
      (org-upwell-test--claim-to (list :url "https://x/z" :name "elsewhere")
                                 '("X") 'confirmed)
      (org-upwell-matrix (org-upwell-test--marker-at-id file "B"))
      (with-current-buffer org-upwell-matrix-buffer
        (should-not (string-match-p "elsewhere"
                                    (substring-no-properties (buffer-string))))
        (org-upwell-matrix-forward-column 3)
        (should (equal "NEXT Second" (nth 2 (org-upwell-matrix--grid-column))))
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (_prompt coll &rest _)
                     (or (seq-find (lambda (l) (string-match-p "elsewhere" l))
                                   coll)
                         (error "elsewhere was not offered")))))
          (org-upwell-matrix-add))
        (should (string-match-p "elsewhere"
                                (substring-no-properties (buffer-string)))))
      (let ((m (org-upwell-find :name "elsewhere")))
        (should (eq 'confirmed
                    (org-upwell-claim-status (plist-get m :claims) "B")))
        ;; brought in, not moved: the heading it came from still holds it
        (should (eq 'confirmed
                    (org-upwell-claim-status (plist-get m :claims) "X")))))))

(ert-deftest org-upwell-test-a-heading-is-not-offered-what-it-holds ()
  "The answer for something already on the grid is a cell, not a prompt --
and a thing said no to can be brought back, because changing your mind is
the ordinary case."
  (org-upwell-test--with-dir
    (org-upwell-test--family)
    (org-upwell-test--claim-to (list :url "https://x/a" :name "held")
                               '("A") 'confirmed)
    (org-upwell-test--claim-to (list :url "https://x/m" :name "maybe")
                               '("A") 'provisional)
    (org-upwell-test--claim-to (list :url "https://x/n" :name "refused")
                               '("A") 'rejected)
    (org-upwell-test--claim-to (list :url "https://x/z" :name "elsewhere")
                               '("X") 'confirmed)
    (let ((labels (mapcar #'car
                          (org-upwell-with-store
                           (org-upwell--unheld-candidates "A")))))
      (should-not (seq-find (lambda (l) (string-match-p "held" l)) labels))
      (should-not (seq-find (lambda (l) (string-match-p "maybe" l)) labels))
      (should (seq-find (lambda (l) (string-match-p "refused" l)) labels))
      (should (seq-find (lambda (l) (string-match-p "elsewhere" l)) labels)))))

(defun org-upwell-test--titles ()
  "The column titles of the grid buffer, in order."
  (with-current-buffer org-upwell-matrix-buffer
    (mapcar (lambda (c) (nth 2 c)) org-upwell-matrix--columns)))

(ert-deftest org-upwell-test-the-root-moves-out-and-in ()
  "A stray file usually came from a neighbouring project, which is a
relation between two families -- invisible until both of their tasks are
columns of one grid."
  (org-upwell-test--with-dir
    (let ((file (org-upwell-test--family)))
      (org-upwell-test--claim-to (list :url "https://x/a" :name "a")
                                 '("A" "A1" "B") 'confirmed)
      ;; standing on the sub-task: the family is its parent's
      (org-upwell-matrix (org-upwell-test--marker-at-id file "A1"))
      (should (equal '("NEXT First" "NEXT Under first")
                     (org-upwell-test--titles)))
      (with-current-buffer org-upwell-matrix-buffer
        (org-upwell-matrix-widen)
        (should (equal '("Project" "NEXT First" "NEXT Under first" "NEXT Second")
                       (org-upwell-test--titles)))
        ;; the top of the file has no family above it
        (should-error (org-upwell-matrix-widen) :type 'user-error)
        ;; and back in, to the column under the cursor
        (org-upwell-matrix-forward-column 1)
        (should (equal "NEXT First" (nth 2 (org-upwell-matrix--grid-column))))
        (org-upwell-matrix-narrow)
        (should (equal '("NEXT First" "NEXT Under first")
                       (org-upwell-test--titles)))
        ;; the first column is the family itself, so there is nowhere to go
        (org-upwell-matrix--goto-index 0)
        (should-error (org-upwell-matrix-narrow) :type 'user-error)))))

(ert-deftest org-upwell-test-a-named-heading-is-the-family-itself ()
  "What somebody picks out of a list is nearly always a container and they
mean what is under it.  Its parent would put every sibling project into
the grid at once."
  (org-upwell-test--with-dir
    (let ((file (org-upwell-test--family)))
      (org-upwell-test--claim-to (list :url "https://x/a" :name "a")
                                 '("A" "A1") 'confirmed)
      (cl-letf (((symbol-function 'org-upwell--read-heading-marker)
                 (lambda () (org-upwell-test--marker-at-id file "A"))))
        ;; named under a prefix argument
        (org-upwell-matrix nil t)
        (should (equal '("NEXT First" "NEXT Under first")
                       (org-upwell-test--titles)))
        ;; and named again from inside the grid
        (with-current-buffer org-upwell-matrix-buffer
          (org-upwell-matrix-widen)
          (should (equal '("Project" "NEXT First" "NEXT Under first"
                           "NEXT Second")
                         (org-upwell-test--titles)))
          (org-upwell-matrix-choose)
          (should (equal '("NEXT First" "NEXT Under first")
                         (org-upwell-test--titles)))))
      ;; stood on, the same heading gives its parent's family instead
      (org-upwell-matrix (org-upwell-test--marker-at-id file "A"))
      (should (equal '("Project" "NEXT First" "NEXT Under first" "NEXT Second")
                     (org-upwell-test--titles))))))

(ert-deftest org-upwell-test-in-and-out-follow-the-indent ()
  "The list above the grid draws the family as an indented tree, so the key
that moves to a child has to point the way the child sits.  The agenda has
`<\=' the other way round and no tree on screen to disagree with."
  (org-upwell-test--with-dir
    (let ((file (org-upwell-test--family)))
      (org-upwell-test--claim-to (list :url "https://x/a" :name "a")
                                 '("A") 'confirmed)
      (org-upwell-matrix (org-upwell-test--marker-at-id file "B"))
      (with-current-buffer org-upwell-matrix-buffer
        (let (parent child)
          (goto-char (point-min))
          (search-forward "NEXT First")
          (goto-char (match-beginning 0))
          (setq parent (current-column))
          (search-forward "NEXT Under first")
          (goto-char (match-beginning 0))
          (setq child (current-column))
          ;; the child is drawn to the right of its parent
          (should (< parent child))))
      ;; so right goes to the child and left comes back out
      (should (eq 'org-upwell-matrix-narrow
                  (lookup-key org-upwell-matrix-mode-map (kbd ">"))))
      (should (eq 'org-upwell-matrix-widen
                  (lookup-key org-upwell-matrix-mode-map (kbd "<")))))))

(ert-deftest org-upwell-test-the-cursors-column-is-named-in-the-list ()
  "Two characters is not a word, and the echo area is gone the moment
anything else speaks."
  (org-upwell-test--with-dir
    (let ((file (org-upwell-test--family)))
      (org-upwell-test--claim-to (list :url "https://x/a" :name "a")
                                 '("A") 'confirmed)
      (org-upwell-matrix (org-upwell-test--marker-at-id file "B"))
      (with-current-buffer org-upwell-matrix-buffer
        ;; `overlayp' is true of a deleted overlay and its ends read nil, so
        ;; whether it is live is `overlay-buffer'.
        (cl-flet ((marked ()
                    (let ((o org-upwell-matrix--column-overlay))
                      (and (overlayp o) (overlay-buffer o)
                           (buffer-substring-no-properties
                            (overlay-start o) (overlay-end o))))))
          ;; the grid opens on the first column, and says so without waiting
          (should (string-match-p "Project" (or (marked) "")))
          (org-upwell-matrix-forward-column)
          (org-upwell-matrix-show-column)
          (should (string-match-p "NEXT First" (or (marked) "")))
          (should-not (string-match-p "Under" (or (marked) "")))
          ;; off the grid, nothing is claimed
          (goto-char (point-min))
          (org-upwell-matrix-show-column)
          (should-not (marked)))
        ;; and it is the cursor that asks the question, not a keypress
        (should (memq 'org-upwell-matrix-show-column post-command-hook))))))

(ert-deftest org-upwell-test-going-to-a-heading-leaves-the-grid-up ()
  "A grid is a place somebody is choosing from, so the heading it sends them
to cannot be put in its own window: doing that deletes the very thing the
next choice would be made from.  The frame with nothing but the grid on it
is exactly when the rule has to hold."
  (org-upwell-test--with-dir
    (let ((file (org-upwell-test--family)))
      (org-upwell-test--claim-to (list :url "https://x/a" :name "a")
                                 '("A" "B") 'confirmed)
      (org-upwell-matrix (org-upwell-test--marker-at-id file "B"))
      (let ((grid (get-buffer-window org-upwell-matrix-buffer))
            target)
        (should (window-live-p grid))
        (select-window grid)
        (delete-other-windows grid)
        (should (= 1 (length (window-list nil 'nomini))))
        (with-current-buffer org-upwell-matrix-buffer
          (org-upwell-matrix-forward-column 3)
          (should (equal "NEXT Second"
                         (nth 2 (org-upwell-matrix--grid-column))))
          (setq target (marker-buffer (nth 4 (org-upwell-matrix--grid-column))))
          (org-upwell-matrix-goto))
        ;; the grid is still up, the heading is beside it, and the cursor is
        ;; in the heading -- going somewhere means arriving
        (should (window-live-p (get-buffer-window org-upwell-matrix-buffer)))
        (should (window-live-p (get-buffer-window target)))
        (should (eq (window-buffer (selected-window)) target))
        (with-current-buffer target
          (should (equal "NEXT Second" (org-get-heading t t t t))))))))

(ert-deftest org-upwell-test-what-nothing-holds-is-drawn-under-the-grid ()
  "Taking a thing off a heading is easy here -- the mark is in front of you.
Putting one on meant naming it from memory in a prompt.  Remembering what is
not on the screen is the expensive part, so the candidates are on it."
  (org-upwell-test--with-dir
    (let ((file (org-upwell-test--family)))
      (org-upwell-test--claim-to (list :url "https://x/held" :name "held")
                                 '("A") 'confirmed)
      (org-upwell-save (list :url "https://x/loose" :name "loose thing"))
      (org-upwell-matrix (org-upwell-test--marker-at-id file "B"))
      (with-current-buffer org-upwell-matrix-buffer
        (let* ((text (substring-no-properties (buffer-string)))
               (rule (string-search "attached to nothing" text))
               (below (and rule (substring text rule))))
          (should rule)
          (should (string-match-p "loose thing" below))
          ;; and only what nothing holds is down there
          (should-not (string-match-p "held" below)))
        ;; a row of this grid, which is what lets every row command reach it
        (goto-char (point-min))
        (should (search-forward "loose thing" nil t))
        (beginning-of-line)
        (should (equal "loose thing"
                       (plist-get (org-upwell-matrix--item-at-point) :name)))))))

(ert-deftest org-upwell-test-a-loose-row-is-attached-by-filling-a-cell ()
  "Its cells are empty, which is what makes it usable without a command of
its own: the key that answers a proposal is the key that attaches a thing
nothing holds, because both are saying it belongs here."
  (org-upwell-test--with-dir
    (let ((file (org-upwell-test--family)))
      (org-upwell-test--claim-to (list :url "https://x/held" :name "held")
                                 '("A") 'confirmed)
      (org-upwell-save (list :url "https://x/loose" :name "loose thing"))
      (org-upwell-matrix (org-upwell-test--marker-at-id file "B"))
      (with-current-buffer org-upwell-matrix-buffer
        (goto-char (point-min))
        (should (search-forward "loose thing" nil t))
        (beginning-of-line)
        ;; column 2 is NEXT First
        (org-upwell-matrix--goto-index 1)
        (should (equal "NEXT First" (nth 2 (org-upwell-matrix--grid-column))))
        (should-not (org-upwell-matrix--status
                     (org-upwell-matrix--item-at-point)
                     (org-upwell-matrix--grid-column)))
        (org-upwell-matrix-keep))
      (let ((m (org-upwell-find :name "loose thing")))
        (should (eq 'confirmed
                    (org-upwell-claim-status (plist-get m :claims) "A"))))
      ;; and it has left the block, because nothing is no longer true of it
      (with-current-buffer org-upwell-matrix-buffer
        (let* ((text (substring-no-properties (buffer-string)))
               (rule (string-search "attached to nothing" text)))
          (should (string-match-p "loose thing" text))
          (when rule
            (should-not (string-match-p "loose thing"
                                        (substring text rule)))))))))

(ert-deftest org-upwell-test-no-rule-where-nothing-is-loose ()
  "A rule over an empty block is a heading for nothing."
  (org-upwell-test--with-dir
    (let ((file (org-upwell-test--family)))
      (org-upwell-test--claim-to (list :url "https://x/held" :name "held")
                                 '("A") 'confirmed)
      (org-upwell-matrix (org-upwell-test--marker-at-id file "B"))
      (with-current-buffer org-upwell-matrix-buffer
        (should-not (string-match-p "attached to nothing"
                                    (substring-no-properties (buffer-string))))))))

(ert-deftest org-upwell-test-both-blocks-are-one-grid ()
  "Two blocks of one grid whose name columns disagreed would be two grids."
  (org-upwell-test--with-dir
    (let ((file (org-upwell-test--family)))
      (org-upwell-test--claim-to (list :url "https://x/a" :name "short")
                                 '("A") 'confirmed)
      (org-upwell-save
       (list :url "https://x/b"
             :name "a loose name much longer than the held one above it"))
      (org-upwell-matrix (org-upwell-test--marker-at-id file "B"))
      (with-current-buffer org-upwell-matrix-buffer
        ;; sized over the short held name alone, the long loose one is cut
        (should (string-match-p
                 (regexp-quote "a loose name much longer than the held one")
                 (substring-no-properties (buffer-string))))))))

;; Declared here as they are in org-upwell-plan.el: a bare `defvar' marks a
;; symbol special only in the file it appears in, and this file let-binds them.
(defvar org-foresight-signal-functions)
(defvar org-foresight-signal-kinds)
(defvar org-foresight-signal-commands)
(defvar org-foresight-signal-summarised)

(ert-deftest org-upwell-test-the-board-is-told-where-the-unclaimed-are-settled ()
  "A store is what was seen, so most of what is in it was never work and the
unclaimed run to hundreds.  Drawn row by row on the board they would push
the rest of the page off the screen; the number is the news, and the grid is
where it is settled -- so the group says both and neither alone."
  (require 'org-upwell-plan)
  ;; `org-upwell-plan-contribute' rather than `-setup': the setup only says
  ;; when, and a test cannot make a feature present by saying so.
  (let ((org-foresight-signal-functions nil)
        (org-foresight-signal-kinds nil)
        (org-foresight-signal-commands nil)
        (org-foresight-signal-summarised nil))
    (org-upwell-plan-contribute)
    (should (member org-upwell-signal-unclaimed
                    org-foresight-signal-summarised))
    (should (eq 'org-upwell-matrix
                (cdr (assoc org-upwell-signal-unclaimed
                            org-foresight-signal-commands))))
    ;; and switching off puts the board back as it was
    (org-upwell-plan-teardown)
    (should-not (member org-upwell-signal-unclaimed
                        org-foresight-signal-summarised))
    (should-not (assoc org-upwell-signal-unclaimed
                       org-foresight-signal-commands))))

(ert-deftest org-upwell-test-the-grid-forgets-what-was-marked ()
  "A grid is read to find the things that should not be in the store, and
they are found several at a time.  The bench\'s rule: marks when there are
any, this line when there are none."
  (org-upwell-test--with-dir
    (let ((file (org-upwell-test--family)))
      (dolist (n '("one" "two" "three"))
        (org-upwell-test--claim-to (list :url (concat "https://x/" n) :name n)
                                   '("A") 'confirmed))
      (org-upwell-matrix (org-upwell-test--marker-at-id file "B"))
      (with-current-buffer org-upwell-matrix-buffer
        (dolist (n '("one" "three"))
          (goto-char (point-min))
          (should (search-forward n nil t))
          (beginning-of-line)
          (org-upwell-matrix-toggle-mark))
        (should (= 2 (length org-upwell-matrix--marked)))
        ;; the marked rows say so
        (goto-char (point-min))
        (should (search-forward "one" nil t))
        (beginning-of-line)
        (should (looking-at-p "\\*"))
        (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
          (org-upwell-matrix-forget))
        ;; and the marks go with them
        (should-not org-upwell-matrix--marked))
      (should (equal '("two")
                     (mapcar (lambda (m) (plist-get m :name))
                             (org-upwell-live-items)))))))

(ert-deftest org-upwell-test-with-no-marks-the-row-is-the-target ()
  "Marks when there are any, this line when there are none -- so the key
does the obvious thing before anybody has learnt about marking."
  (org-upwell-test--with-dir
    (let ((file (org-upwell-test--family)))
      (dolist (n '("one" "two"))
        (org-upwell-test--claim-to (list :url (concat "https://x/" n) :name n)
                                   '("A") 'confirmed))
      (org-upwell-matrix (org-upwell-test--marker-at-id file "B"))
      (with-current-buffer org-upwell-matrix-buffer
        (goto-char (point-min))
        (should (search-forward "one" nil t))
        (beginning-of-line)
        (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
          (org-upwell-matrix-forget)))
      (should (equal '("two")
                     (mapcar (lambda (m) (plist-get m :name))
                             (org-upwell-live-items)))))))

(ert-deftest org-upwell-test-unmarking-leaves-everything-else-alone ()
  "Marking is a list to act on, not an act."
  (org-upwell-test--with-dir
    (let ((file (org-upwell-test--family)))
      (dolist (n '("one" "two"))
        (org-upwell-test--claim-to (list :url (concat "https://x/" n) :name n)
                                   '("A") 'confirmed))
      (org-upwell-matrix (org-upwell-test--marker-at-id file "B"))
      (with-current-buffer org-upwell-matrix-buffer
        (goto-char (point-min))
        (should (search-forward "one" nil t))
        (beginning-of-line)
        (org-upwell-matrix-toggle-mark)
        (should (= 1 (length org-upwell-matrix--marked)))
        ;; pressing it again on the same row takes the mark off
        (goto-char (point-min))
        (should (search-forward "one" nil t))
        (beginning-of-line)
        (org-upwell-matrix-toggle-mark)
        (should-not org-upwell-matrix--marked)
        ;; and unmark-all clears whatever is left
        (goto-char (point-min))
        (should (search-forward "two" nil t))
        (beginning-of-line)
        (org-upwell-matrix-toggle-mark)
        (org-upwell-matrix-unmark-all)
        (should-not org-upwell-matrix--marked))
      ;; nothing was forgotten by any of it
      (should (= 2 (length (org-upwell-items)))))))

(ert-deftest org-upwell-test-the-headings-are-coloured-like-headings ()
  "The list above the grid is an excerpt of an outline, so it is coloured
like one.  The indent says the depth; the colour says it in the way the
reader has been reading it all day."
  (org-upwell-test--with-dir
    (let ((file (org-upwell-test--family)))
      (org-upwell-test--claim-to (list :url "https://x/a" :name "a")
                                 '("A") 'confirmed)
      (org-upwell-matrix (org-upwell-test--marker-at-id file "B"))
      (with-current-buffer org-upwell-matrix-buffer
        (pcase-dolist (`(,title . ,face)
                       '(("Project" . org-level-1)
                         ("NEXT First" . org-level-2)
                         ("NEXT Under first" . org-level-3)))
          (goto-char (point-min))
          (should (search-forward title nil t))
          (should (eq face (get-text-property (match-beginning 0) 'face))))))))

(ert-deftest org-upwell-test-a-long-name-does-not-take-the-directory ()
  "A path cut to a handful of columns has no end left to keep, and two rows
both called \"report.xlsx\" are told apart by nothing else on the line.  So
the name gives way first: it keeps its beginning, which is most of what a
name says."
  (org-upwell-test--with-dir
    (let ((file (org-upwell-test--family)))
      ;; long enough that the name would take the whole room if it could
      (dolist (spec '(("/srv/share/2026/acme/kickoff"
                       . "Vendor day kickoff deck rev3 final as circulated.pptx")
                      ("/srv/share/2026/beta/reports"
                       . "Quarterly board pack draft with appendix and notes.xlsx")))
        (org-upwell-test--claim-to
         (list :path (concat (car spec) "/" (cdr spec)) :name (cdr spec))
         '("A") 'confirmed))
      (org-upwell-matrix (org-upwell-test--marker-at-id file "B"))
      (with-current-buffer org-upwell-matrix-buffer
        (let ((text (substring-no-properties (buffer-string))))
          ;; the part of the path that says which of the two it is
          (should (string-match-p "acme/kickoff" text))
          (should (string-match-p "beta/reports" text)))))))

(ert-deftest org-upwell-test-the-widths-keep-the-frame ()
  "Whatever is asked for, the row still has to fit the window it is drawn
in: the name and the where together are the room, and the room is what is
left after the grid.

And the share the path may take is a share, not a number.  Held to a fixed
one it was the room that bound the column on a narrow frame and the number
on a wide one, so widening the window stopped giving the path any more of
it."
  (let* ((columns '((1 "a" "A" 1 nil) (2 "b" "B" 2 nil)))
         (grid (max 1 (1- (* 2 (length columns)))))
         (fixed (+ 2 grid 2 6 2 2))
         ;; a long name *and* a long path: the floor only means anything
         ;; where the where column has something to ask for
         (rows (list (list :name (make-string 200 ?x)
                           :path "/srv/share/2026/quarter/acme/kickoff/deck.pptx")))
         (at (lambda (w) (org-upwell-matrix--widths rows columns w))))
    (dolist (w '(80 160))
      (let ((widths (funcall at w)))
        (should (<= (+ (car widths) (cdr widths)) (- w fixed)))
        ;; not squeezed to nothing by a very long name
        (should (>= (cdr widths) 16))))
    ;; a wider window gives the path more of itself
    (should (> (cdr (funcall at 160)) (cdr (funcall at 80))))
    ;; but never more than the longest path asks for
    (should (<= (cdr (funcall at 400))
                (string-width (org-upwell--item-where (car rows)))))))

(ert-deftest org-upwell-test-twenty-columns-fit-and-are-numbered ()
  "Titles as column headers fit six or eight, cut to four characters each,
which is not a word.  Numbers fit twenty -- and past nine a single digit
cannot say which of 1 and 11 it is, so the ruler grows a second line."
  (org-upwell-test--with-dir
    (let ((file (org-upwell-test--write-journal
                 (concat "* Project\n:PROPERTIES:\n:ID: P\n:END:\n"
                         (mapconcat
                          (lambda (i)
                            (format "** NEXT Task %d\n:PROPERTIES:\n:ID: T%d\n:END:\n" i i))
                          (number-sequence 1 19) "")))))
      ;; a real path, so the where column has something to want: uncapped it
      ;; would take the room the grid needs
      (org-upwell-test--claim-to
       (list :path (expand-file-name "a/deep/tree/of/directories/a.pptx" dir)
             :name "a document")
       '("T1" "T19") 'confirmed)
      (org-upwell-matrix (org-upwell-test--marker-at-id file "P"))
      (with-current-buffer org-upwell-matrix-buffer
        (let ((lines (split-string (substring-no-properties (buffer-string)) "\n")))
          (should (= 20 (length org-upwell-matrix--columns)))
          (dolist (line lines)
            (should (<= (string-width line) 80)))
          ;; two ruler lines, the tens over the units
          (let ((units (seq-position lines nil
                                     (lambda (l _)
                                       (string-match-p "1 2 3 4 5 6 7 8 9 0" l)))))
            (should units)
            (should (string-match-p "1 1 1 1" (nth (1- units) lines)))))))))

(ert-deftest org-upwell-test-work-directories-are-the-marked-ones ()
  "The list is of headings that carry the property, each once.

Marked and not guessed, because a list half of which says \"probably here\"
is a list that has to be audited, and one that has to be audited is one
nobody trusts twice.  And carried, not inherited: the property answers for
every task under a project, so reading it with inheritance would offer the
same folder once per task beneath it."
  (org-upwell-test--with-dir
    (org-upwell-test--write-journal
     (concat "* Work\n** Acme\n:PROPERTIES:\n:UPWELL_DIR: " org-directory
             "acme/\n:END:\n"
             "*** A task under it\n"
             "*** Invoices\n:PROPERTIES:\n:UPWELL_DIR: " org-directory
             "acme/invoice/\n:END:\n"
             "* Nothing marked here\n"
             ;; Words that look like the property but are not it.  The list
             ;; is found by reading the files, so what it finds has to be
             ;; asked whether it is really the heading\'s property -- a line
             ;; in an example block says nothing about where work is done.
             "* Notes about the property\n"
             "#+begin_example\n:UPWELL_DIR: " org-directory
             "not-a-real-one/\n#+end_example\n"))
    (let* ((org-refile-use-outline-path 'file)
           (pairs (org-upwell-work-directories)))
      ;; the two that carry one, and none of: the task that merely inherits
      ;; it, the heading that marks nothing, the prose that mentions it
      (should (equal '("journal.org/Work/Acme" "journal.org/Work/Acme/Invoices")
                     (mapcar #'car pairs)))
      (should (equal (list (directory-file-name (expand-file-name
                                                 (concat org-directory "acme")))
                           (directory-file-name (expand-file-name
                                                 (concat org-directory
                                                         "acme/invoice"))))
                     (mapcar #'cdr pairs))))))

(ert-deftest org-upwell-test-a-work-directory-line-carries-both-halves ()
  "One line, the heading and the folder, and either finds it.

Which half comes to mind is not the same on two consecutive days, so the
line has to hold both -- and both are cut from the left when they have to
be, because the end is what tells two of them apart: the leaf of an outline
path and the leaf of a folder, for one reason."
  (let* ((pairs '(("a/very/long/outline/path/that/goes/on/and/on/past/any/reasonable/width"
                   . "/home/someone/Documents/projects/acme")
                  ("short" . "/home/someone/tax")))
         (rows (org-upwell--work-directory-rows pairs))
         (lines (mapcar (lambda (r) (substring-no-properties (car r))) rows)))
    ;; the long one is cut, and what survives is its end
    (should (string-match-p "past/any/reasonable/width" (nth 0 lines)))
    (should (string-prefix-p "…" (nth 0 lines)))
    ;; both lines start their folder in the same column
    (let ((at (lambda (l)
                (- (string-width l)
                   (string-width (car (last (split-string l "  +" t))))))))
      (should (= (funcall at (nth 0 lines)) (funcall at (nth 1 lines)))))
    ;; and the folder each line stands for is answerable from the line
    (let ((org-upwell--work-directory-offered rows))
      (should (equal "/home/someone/tax"
                     (org-upwell-offered-work-directory (nth 1 lines))))
      (should-not (org-upwell-offered-work-directory "not a line here")))))

(ert-deftest org-upwell-test-finding-a-work-directory-opens-it ()
  "Choosing a line opens that folder in dired, and a folder that has gone
says so rather than opening something else.

The whole command: the answer is a place to stand, and standing in it is
what the reader asked for."
  (org-upwell-test--with-dir
    (make-directory (expand-file-name "acme" org-directory))
    (make-directory (expand-file-name "tax" org-directory))
    (org-upwell-test--write-journal
     (concat "* Work\n** Acme\n:PROPERTIES:\n:UPWELL_DIR: " org-directory
             "acme/\n:END:\n"
             "* Home\n** Tax\n:PROPERTIES:\n:UPWELL_DIR: " org-directory
             "tax/\n:END:\n"))
    (let ((org-refile-use-outline-path 'file)
          (opened nil))
      ;; the second one, so that answering with the first would be an
      ;; answer to a question nobody asked
      (cl-letf (((symbol-function 'dired) (lambda (d &rest _) (setq opened d)))
                ((symbol-function 'completing-read)
                 (lambda (_prompt coll &rest _)
                   (nth 1 (all-completions "" coll)))))
        (org-upwell-find-work-directory))
      (should (equal (directory-file-name
                      (expand-file-name (concat org-directory "tax")))
                     opened)))
    ;; nothing marked at all: said, not an empty prompt.  Its own scratch
    ;; dir, because the file written above is open and the list is read from
    ;; the buffers -- which is right, and makes rewriting the file underneath
    ;; one a poor way to ask a second question.
    (org-upwell-test--with-dir
      (org-upwell-test--write-journal "* Work\n** Acme\n")
      (should-error (org-upwell-find-work-directory) :type 'user-error))))

(provide 'org-upwell-test)

;;; org-upwell-test.el ends here
