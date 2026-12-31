;;; my-app-org.el --- Org itself -*- lexical-binding: t; -*-

;;; Commentary:
;; Org as a way of recording: files, capture, refile, clocking, roam, export.
;;
;; What today looks like is the other question and lives in
;; my-app-org-agenda.el -- the agenda, org-foresight, the timeline, the
;; blocks.  The line between the two files is that one: this file is
;; about how a thing gets written down and found again, that one is about a
;; day.
;;
;; Recording model.  Two structures carry everything:
;;
;;   headline -- a *subject*.  Addressable: it takes an ID, a TODO state, tags,
;;               properties, SCHEDULED/DEADLINE, a LOGBOOK; it can be refiled,
;;               archived, linked to, surfaced in the agenda, indexed as a node.
;;   note     -- *what happened to* a subject: a plain list item carrying an
;;               inactive timestamp (`org-add-note', C-c C-z).  Not addressable,
;;               no state, never in the agenda.
;;
;; The test is one question: will this be looked up, moved, or given a state on
;; its own later?  Yes -> headline.  "More about something that already exists"
;; -> note.  Notes are cheap and headlines are expensive, so high-frequency
;; recording goes through notes; only things needing an identity become
;; headlines.
;;
;; Time is recorded at two levels of commitment.  `journal.org' feeds
;; `org-agenda-files' (see `my/find-todo-files'), clock reports and the weekly
;; review, so writing there carries weight -- that is by design.  The daily
;; notes under `org-roam-dailies-directory' carry none: fleeting thoughts,
;; feelings, questions, fragments.  Whatever grows there gets promoted, either
;; to a node (`org-roam-refile') or to a task in journal.org (`org-refile').
;;
;; What to record, where it goes, how to get there:
;;
;;   anything at all, to sort later     journal.org datetree   C-c c i
;;   work that interrupted, clocked     journal.org datetree   C-c c t
;;   a thought, feeling, fragment       today's daily note     C-c n z n
;;   a subject inside today             today's daily note     C-c n z d
;;   more about the clocked task        that task              C-c c c
;;   more about the entry at point      that entry             C-c C-z
;;   more about a distant node          that node's Log        C-c c n
;;   a new subject                      a new node             C-c n f / C-c n c
;;   a choice point (ACT)               the value it is about  C-c c a
;;
;; Records with a shape.  Some of what is recorded here is not prose but a
;; *kind of thing* -- a choice point -- and those are written to a form rather
;; than freely.  A shaped record is three decisions, and they are worth making
;; together:
;;
;;   where it goes    a named place, so it is never "somewhere in the notes"
;;   what it holds    fixed fields, asked in order by the capture
;;   how it is read   a dynamic block, a column view, or the eye once a month
;;
;; Free text still belongs in them -- inside the shape, in the fields meant for
;; it.  The shape is what makes a hundred of them comparable later; the prose is
;; what makes any one of them worth keeping.
;;
;; They live here, in this file, and none of it is a package.  Org already has
;; the parts (capture prompts, property drawers, `#+COLUMNS:', date trees), and
;; there is a structural reason too: `org-capture-templates' is one `setq', so
;; a template kept in another file is a template that gets thrown away when
;; this one runs.  That is not hypothetical -- it happened to the "i" template
;; and went unnoticed for a while.  When the *reading* side is written a third
;; time, that is the thing worth extracting.
;;
;;; Code:

;; Shared by the capture templates below, the org-roam templates and
;; `my/org-roam-node-log-target'.  Defined at top level so every use-package
;; block can see them regardless of load order.

;; Every node accumulates its notes under one heading of this name -- daily
;; notes and subject nodes alike -- so there is a single word to
;; remember.  It is also a structural requirement: an `item' capture whose
;; target is not a heading searches the *whole buffer* for a list to join (see
;; `org-capture-place-item'), which would let a note land under an unrelated
;; heading.  A container heading makes the destination deterministic.
(defconst my/org-log-heading "Log")

;; Same shape `org-store-log-note' produces, so capture-written notes and
;; C-c C-z notes are indistinguishable in the file.  The bare prefix is for
;; templates that place the cursor elsewhere and leave the note to be typed.
(defconst my/org-note-prefix "- Note taken on %U \\\\\n  ")
(defconst my/org-note-template (concat my/org-note-prefix "%?"))

;; Notes filed onto a node from somewhere else: keep the link back to wherever
;; the thought occurred, and pull in the region if one is active.  `%i' repeats
;; the characters leading up to it on every line (see `org-capture-fill-template'),
;; so a multi-line region stays indented as item continuation.
(defconst my/org-node-note-template (concat my/org-note-prefix "%a\n  %i%?"))

;; The daily file is already the date, by name and by title; a date heading
;; inside it would only repeat that.
(defconst my/org-daily-head "#+title: %<%Y-%m-%d>\n")

;; Some directories of memex hold Org files that are not notes: archive/
;; what has been put away, sources/ the records of org-moor's sources,
;; claude/ the procedures and glossaries Claude works from.  Whatever lists
;; the notes -- the heading search, the agenda, org-roam, org-moor -- leaves
;; them out, all from this one list.  Only the directory directly under
;; memex is meant: one of the same name further down holds notes like any
;; other.  A search of the text is another matter: `:rg' goes by
;; `project-vc-ignores' below, and finds what is in claude/.
(defconst my/org-unlisted-directories '("archive" "sources" "claude")
  "Directories directly under `org-directory' whose Org files are not notes.")

(defun my/org-unlisted-regexp ()
  "Regexp matching any path inside one of `my/org-unlisted-directories'.
Anchored on the name of `org-directory' rather than on its full path, so an
abbreviated, expanded or true name of the same file all match."
  (concat "/" (regexp-quote (file-name-nondirectory
                             (directory-file-name org-directory)))
          "/" (regexp-opt my/org-unlisted-directories) "/"))

(defun my/org-unlisted-file-p (file)
  "Non-nil when FILE is inside one of `my/org-unlisted-directories'.
A directory is asked about by its directory name, with the trailing slash.
Case is ignored: Windows names a directory Archive as readily as archive."
  (and file org-directory
       (let ((case-fold-search t))
         (string-match-p (my/org-unlisted-regexp) file))))

;; What is Org is told by the name, or by the first line.  Claude Desktop on
;; Windows does not read .org files, so there a note is sometimes kept as
;; .txt with `-*- mode: org -*-' on its first line.  Emacs opens such a file
;; in Org by itself; what has to be told is everything that lists files by
;; extension, and all of that asks here, so that none of them disagree.  A
;; .txt without the line stays plain text.
(defun my/org-file-p (file)
  "Non-nil when FILE is Org by its name, or a .txt that says so.
A .txt says so with `-*- mode: org -*-' or `-*- org -*-' on its first
line.  Their archives, .org_archive and .txt_archive, go by the same rule."
  (let ((case-fold-search t))
    (cond
     ((string-match-p "\\.org\\(?:_archive\\)?\\'" file) t)
     ((and (string-match-p "\\.txt\\(?:_archive\\)?\\'" file)
           (file-regular-p file)
           (file-readable-p file))
      (with-temp-buffer
        ;; The first line only, as bytes: the cookie is ASCII whatever the
        ;; file is encoded in.
        (insert-file-contents-literally file nil 0 1024)
        (goto-char (point-min))
        (re-search-forward
         (concat "-\\*-[ \t]*\\(?:\\(?:.*;[ \t]*\\)?mode:[ \t]*\\)?org"
                 "[ \t]*\\(?:;.*\\)?-\\*-")
         (line-end-position) t))))))

(defun my/org-files-under (dir &optional predicate archivep)
  "List the Org files under DIR, as `my/org-file-p' has it.
PREDICATE is asked about each directory, and nil keeps out of it.  With
ARCHIVEP, archive files are listed as well."
  (seq-filter #'my/org-file-p
              (directory-files-recursively
               dir
               (if archivep
                   "\\.\\(?:org\\|txt\\)\\(?:_archive\\)?\\'"
                 "\\.\\(?:org\\|txt\\)\\'")
               nil predicate)))

(use-package org
  ;; The Org Emacs ships, a release, rather than a clone of Org's development
  ;; branch: it changes when Emacs is upgraded and at no other time.
  ;; early-init.el names it among the built-in packages, so that a package
  ;; asking for Org is given this one.
  :straight nil
  ;; Waited for, because the keys that reach it do not need it yet.
  ;;
  ;; It used to be demanded, on the argument that Org is the first thing
  ;; reached for here and a pause on reaching for it is worse than a slower
  ;; start.  What made that argument necessary was where the keys were bound:
  ;; every one of them sat in `:config', so a deferring keyword anywhere in
  ;; this form left `C-c a' unbound until something else pulled Org in.
  ;;
  ;; The keys that have to work before Org exists are the ones on `global-map',
  ;; and they are below in `:init' now, against commands Org autoloads -- so
  ;; `C-c a' is bound from the start and loads Org when it is pressed.  The
  ;; rest are in `org-mode-map', which cannot be reached without Org anyway.
  ;;
  ;; `:hook' is still not used here: it autoloads the function it hooks, which
  ;; use-package turns into a `:commands', and the hooked functions are defined
  ;; in `:config'.  They go through `my/add-hook' there instead.
  ;;
  ;; What made the wait long was not Org but what was tied to it: the packages
  ;; below each said `:after org\=', so reaching for any one of them brought
  ;; all of them.  They are on their own autoloads now, and Org comes to
  ;; whichever is actually asked for.
  :after evil
  :defer t
  :init
  ;; Reached by one of the keys below, and wanting nothing from Org but the
  ;; directory: `consult-org-heading' is consult's, and opening what it finds
  ;; is what loads Org.  Defined here rather than in `:config' for that
  ;; reason -- a key bound before Org exists has to call something that does.
  ;; Corpus heading nav: jump to any heading under `org-directory'.
  (defun my/consult-org-headings-all (&optional archivep)
    "Consult all headings of the notes under `org-directory'.
Not the directories of `my/org-unlisted-directories'.  With ARCHIVEP
\(\\[universal-argument]), archive files beside the notes as well."
    (interactive "P")
    (unless (and org-directory (file-directory-p org-directory))
      (user-error "Please set a valid `org-directory`"))

    ;; The directory is given without its trailing slash, so it is made a
    ;; directory name before matching.
    (let ((files (my/org-files-under
                  org-directory
                  (lambda (d)
                    (not (my/org-unlisted-file-p (file-name-as-directory d))))
                  archivep)))
      (consult-org-heading nil files)))

  ;; The keys that reach Org from outside it.  Bound before it loads, to the
  ;; commands it autoloads, which is what makes waiting for it possible.
  (my/define-key
   (:map global-map
         :prefix "C-c"
         :key
         "l" #'org-store-link
         "c" #'org-capture
         "a" #'org-agenda
         "]" #'my/consult-org-headings-all)
   (:map global-map
         :prefix "C-c C-x"
         :key
         "C-i" #'org-clock-in
         "C-o" #'org-clock-out
         "C-j" #'org-clock-goto
         "C-|" #'org-clock-goto
         ;; Clocking into something already clocked once is Org's own
         ;; `C-u C-c C-x C-i', which offers the recent ones to choose from.
         "C-z" #'org-resolve-clocks
         "C-e" #'org-clock-modify-effort-estimate))

  (setq system-time-locale "C")
  ;; Set `org-directory' here in `:init' (not `:config') so it is bound before
  ;; org.el loads rather than after.  The agenda-file discovery below depends on
  ;; it and on nothing else in Org, and runs from `emacs-startup-hook'.
  ;; Presetting this defcustom is safe -- org.el will not clobber an
  ;; already-bound value.
  (setq org-directory (file-name-as-directory "~/Documents/memex/"))

  ;; memex's directory-local variables, all in one class: a directory has a
  ;; single class, and naming it for a second one replaces the first.  Set
  ;; from here, so nothing has to be kept inside memex itself.  A directory
  ;; class matches a file by the name it is visited by, so memex is named
  ;; both as written and as its true name.
  ;;
  ;; `org-attach-id-dir': an absolute central ID-keyed store, for memex
  ;; alone.  With the default relative "data/", each note directory gets its
  ;; own store, so moving a subtree between the root and a subdirectory
  ;; breaks `attachment:' links.  A single absolute store makes attachments
  ;; resolve by ID regardless of note location.  Elsewhere -- a document's
  ;; own directory -- Org's default keeps attachments beside
  ;; the file, so the directory moves whole.
  ;;
  ;; `project-vc-ignores': the archive out of `:rg'.  That
  ;; is `project-find-regexp', over the files memex's project lists: what
  ;; Git lists (where memex is no repository, what is in it), less what
  ;; this variable names, read from the directory's local variables.
  ;; claude/ is not among them, so its text is found.
  ;;
  ;; Declared safe here as well as in org-attach: the class is in place from
  ;; startup, and a memex buffer that reads it before org-attach has loaded
  ;; -- a dired listing, say -- would otherwise ask whether to allow it.
  (put 'org-attach-id-dir 'safe-local-variable #'stringp)
  (dir-locals-set-class-variables
   'memex
   `((nil . ((org-attach-id-dir . ,(expand-file-name "data/" org-directory))
             (project-vc-ignores . ("./archive/"))))))
  (dolist (dir (delete-dups (list (expand-file-name org-directory)
                                  (file-truename org-directory))))
    (dir-locals-set-directory-class dir 'memex))

  ;; Agenda-file discovery also lives in `:init' so it is available at startup.
  ;; These helpers depend only on `org-directory', not on org itself.
  (defvar my/org-agenda-exclude-regexps
    '("-fixture\\.\\(?:org\\|txt\\)\\'")
    "Regexps that disqualify a file from `org-agenda-files'.
Matched against each candidate's absolute path; any match drops the file.

Test fixtures carry real TODO keywords, so without this they are
discovered by `my/find-todo-files' and then silently skew every agenda,
clock report and scheduling decision built on `org-agenda-files'.  The
directories of `my/org-unlisted-directories' are dropped as well, for the
same reason: an archived tree has them too.")

  (defun my/org-agenda-file-excluded-p (file)
    "Non-nil when FILE is no agenda file.
That is a file inside one of `my/org-unlisted-directories', or one that
matches a regexp in `my/org-agenda-exclude-regexps'."
    (let ((path (expand-file-name file)))
      (or (my/org-unlisted-file-p path)
          (seq-some (lambda (re) (string-match-p re path))
                    my/org-agenda-exclude-regexps))))

  (defun my/find-org-recursive (&rest dirs)
    "Recursively find all Org files in DIRS (see `my/org-file-p')."
    (seq-mapcat #'my/org-files-under dirs))

  (defun my/find-todo-files (dir)
    "List Org files under DIR with an open (NEXT/ONGO/WAIT) heading via rg.
`.org_archive' files are excluded by rg explicitly (the `*.org' rg type
otherwise matches them).  Falls back to listing every Org file recursively
when rg is unavailable.

rg is given every .txt too, and those that are not Org are dropped from
what it found (see `my/org-file-p').

Both paths end in the same `my/org-agenda-file-excluded-p' filter, so the
agenda file set does not depend on whether rg is installed -- rg's own
`--glob' stays a cheap pre-filter, not a second source of truth."
    (let* ((abs (expand-file-name dir))
           ;; rg writes names in UTF-8 on Windows too, and a name misread
           ;; is a file that cannot be opened to see whether it is Org.
           (coding-system-for-read 'utf-8)
           (files
            (if (executable-find "rg")
                (with-temp-buffer
                  (when (zerop (apply #'call-process
                                      "rg" nil t nil
                                      (append
                                       '("--type-add" "org:*.org"
                                         "--type-add" "org:*.txt"
                                         "-torg"
                                         "--glob" "!*.org_archive"
                                         "-l"
                                         "--no-heading" "--no-config"
                                         "^\\*+ (NEXT|ONGO|WAIT)\\b")
                                       (list abs))))
                    (seq-filter #'my/org-file-p
                                (split-string (buffer-string) "\n" t))))
              ;; fallback if rg is not available
              (my/find-org-recursive abs))))
      (seq-remove #'my/org-agenda-file-excluded-p files)))

  (defun my/org-agenda-files-refresh ()
    "Rebuild `org-agenda-files' from open-task Org files under the main dir."
    (interactive)
    (setq org-agenda-files
          (and (file-directory-p org-directory)
               (my/find-todo-files org-directory))))

  ;; Populate at startup after init finishes (PATH is set by then, org may
  ;; still be unloaded).  Presetting `org-agenda-files' is safe: org.el's
  ;; defcustom will not clobber an already-bound value.
  (add-hook 'emacs-startup-hook #'my/org-agenda-files-refresh)
  :config
  ;; Which line point is on, in the file as well as in the listings built
  ;; from it.  The agenda and the foresight board both mark
  ;; it, and an outline read for minutes at a time is no easier to hold a
  ;; place in than they are.  It costs nothing now that the keyword faces
  ;; keep their colour under it.
  (my/add-hook
   (:hook org-mode-hook :func #'hl-line-mode))
  (my/define-key
   (:map org-mode-map
         :prefix "C-c"
         :key
         "w"       #'org-refile-goto-last-stored
         "C-o"     #'my/org-open-at-point-outside
         "C-v C-b" #'org-dblocks-babel-execute-buffer
         "C-."     #'org-todo)
   (:map org-mode-map
         :key
         "C-RET" #'org-insert-heading-respect-content)
   (:map org-mode-map
         :state normal
         :key
         "RET" #'org-return
         "C-i" #'org-cycle
         "zs"  #'org-narrow-to-subtree)
   (:map org-mode-map
         :state insert
         :key
         "RET" (lambda () (interactive) (org-return t)))
   (:map org-mode-map
         :state motion normal visual insert
         :key
         "M-h" #'org-metaleft
         "M-j" #'org-metadown
         "M-k" #'org-metaup
         "M-l" #'org-metaright
         "M-H" #'org-shiftmetaleft
         "M-L" #'org-shiftmetaright))

  (setq org-startup-folded nil
        org-startup-indented t
        org-startup-truncated nil
        org-startup-with-inline-images t
        org-image-actual-width 800
        org-odd-levels-only nil
        org-indent-indentation-per-level 1
        org-hide-leading-stars nil
        org-hide-block-startup t
        ;; Disable disk PERSISTENCE of the org-element cache.  Our org files live
        ;; under ~/Documents/memex, a junction to ~/some-cloud.../memex, so the
        ;; same file is reachable via two paths; org-persist then stores/reloads
        ;; TWO element-cache entries for it (one per path) and a stale one can
        ;; survive restarts -- making `org-agenda-redo' show old TODO state or
        ;; miss newly added tasks until `org-element-cache-reset'.  Keep the
        ;; in-memory cache (`org-element-use-cache' t) for speed; only stop
        ;; persisting it, so every session starts from a clean, correctly
        ;; invalidated cache.
        org-element-cache-persistent nil
        org-id-link-to-org-use-id t
        org-attach-store-link-p nil
        org-blank-before-new-entry '((heading . auto)
                                     (plain-list-item . auto))
        org-indirect-buffer-display 'current-window
        org-cycle-include-plain-lists 'integrate
        org-M-RET-may-split-line '((default . nil))
        org-todo-keyword-faces '(("ONGO" . my/org-ongo)
                                 ("WAIT" . my/org-wait)
                                 ("DONE" . org-done)
                                 ("DELEG" . org-done)
                                 ("CANCEL" . org-done)))

  ;; A link in a heading keeps the heading's colour and only its underline
  ;; marks it as a link; in the body it keeps `org-link''s colour.
  ;; `org-activate-links' prepends the link face over the level face, so this
  ;; keyword, run after it, prepends the level face back over the link's
  ;; visible part (the one carrying `htmlize-link').  The level faces set no
  ;; underline, so the link's shows through.
  (defun my/org-fontify-heading-links (limit)
    "Give the links in headings up to LIMIT their heading's level face."
    (while (re-search-forward "^\\(\\**\\)\\(\\* \\)\\(.*\\)" limit t)
      (let ((face (org-get-level-face 2))
            (pos (match-beginning 3))
            (end (match-end 3)))
        (while (< pos end)
          (let ((next (next-single-property-change pos 'htmlize-link nil end)))
            (when (get-text-property pos 'htmlize-link)
              (add-face-text-property pos next face))
            (setq pos next)))))
    nil)
  (defun my/org-add-heading-links-keyword ()
    "Run `my/org-fontify-heading-links' after Org's own keywords."
    (setq org-font-lock-extra-keywords
          (append org-font-lock-extra-keywords
                  '((my/org-fontify-heading-links)))))
  (my/add-hook
   (:hook org-font-lock-set-keywords-hook
          :func #'my/org-add-heading-links-keyword))

  ;; Blocks start folded (`org-hide-block-startup'), so a long quote or src
  ;; block does not stretch the outline.  But opening a heading with C-i is
  ;; asking to read its body, and the blocks are part of that body -- the
  ;; words of a source, what the reader is shown -- so the ones in the
  ;; heading's own text open with it.  Both `children' and `subtree' count:
  ;; a heading with no sub-headings skips `children' and opens straight to
  ;; `subtree' ("SUBTREE (NO CHILDREN)").  Only the heading's own text is
  ;; opened; its sub-headings' blocks stay folded, so a subtree opened whole
  ;; stays an overview.  C-i on a #+begin_ line folds that one block again.
  (defun my/org-cycle-show-blocks (state)
    "Open the blocks in the body of the heading C-i has just opened to STATE."
    (when (memq state '(children subtree))
      (save-excursion
        (org-back-to-heading t)
        (org-fold-region (point) (save-excursion (outline-next-heading) (point))
                         nil 'block))))
  (my/add-hook
   (:hook org-cycle-hook :func #'my/org-cycle-show-blocks))

  (defun my/org-return-in-evil-normal (orig-fn &rest args)
    "Prevent newline when pressing RET in evil normal state."
    (if (not (eq evil-state 'insert))
        (cl-letf (((symbol-function 'newline-and-indent) #'evil-ret-and-indent)
                  ((symbol-function 'newline) #'evil-ret))
          (apply orig-fn args))
      (apply orig-fn args)))
  
  (advice-add 'org-return :around #'my/org-return-in-evil-normal)

  ;; Fallback target for capture templates whose file part is the empty string
  ;; (see `org-capture-expand-file').  Every template here names its own file,
  ;; so this is only a sane default; project.org is a flat (non-datetree) file.
  (setq org-default-notes-file (concat org-directory "project.org"))

  (defvar my/org-journal-file (concat org-directory "journal.org"))

  (setq org-return-follows-link t)
  
  ;; Which files Emacs reads and which the OS opens is decided once, in
  ;; my-files-ops.el (`my/open-file'), for Dired, Org links and org-moor
  ;; alike; these entries only hand Org's links to it.  Org's own defaults
  ;; would open every PDF outside, which Emacs reads here.  moor: links
  ;; open their replicas through the same `org-file-apps', C-u and C-u C-u
  ;; included.  RET opens a link so; C-c C-o, outside, as it does in Dired.
  (setq org-file-apps
        `((remote . emacs)
          (auto-mode . emacs)
          ,@(my/open-org-file-apps)))

  ;; Refile Settings.  A *static* target list (built from these files), so
  ;; standard `org-refile' narrowing works with orderless+migemo.
  ;; maxlevel 6 covers the deepest current heading (project.org/memex.org at 5)
  ;; plus one level of headroom for sub-entries under journal datetree tasks
  ;; (year/month/day = 1-3, captured entry = 4).
  (setq org-refile-targets
        `((nil :maxlevel . 6)
          (org-agenda-files :maxlevel . 6)))
  
  (setq org-refile-use-outline-path 'file
        org-outline-path-complete-in-steps nil
        org-refile-allow-creating-parent-nodes nil)

  ;; Archive behavior
  (setq org-archive-location "%s_archive::"
        org-cycle-open-archived-trees nil
        org-sparse-tree-open-archived-trees nil
        org-columns-skip-archived-trees t)
  
  ;; Timestamp
  (defvar org-time-was-given)      ; dynamically scoped by `org-read-date'
  (defvar org-end-time-was-given)

  (defun my/org-time-stamp-in-evil-insert (orig-fn &rest args)
    "Insert org timestamp with proper evil state handling."
    (if (memq evil-state '(motion normal visual))
        (let ((orig-state evil-state))
          (evil-open-below 1)
          (apply orig-fn args)
          (evil-change-state orig-state))
      (apply orig-fn args)))
  
  (advice-add 'org-time-stamp :around #'my/org-time-stamp-in-evil-insert)
  
  ;; Log
  ;;
  ;; One axis decides the state: *whose move is it, and does it come back to
  ;; me?*  Not "how far along is it" -- progress is what the clock and the
  ;; effort are for.
  ;;
  ;;   NEXT / ONGO  mine                                   todo
  ;;   WAIT         theirs, and it comes back to me        todo
  ;;   DELEG        theirs, and it does not -- I am out    done
  ;;   DONE/CANCEL  over                                   done
  ;;
  ;; So DELEG does not mean "delegated", it means *handed over for good*: the
  ;; case where the work left my accountability with it.  Work given to a
  ;; report is WAIT, because the result returns and I am still answerable for
  ;; it -- and it stays under its own name, with the heading saying who has it
  ;; and SCHEDULED saying when to ask.  A separate "receive X's report" task is
  ;; the same fact written twice.
  ;;
  ;; The sequence below already reads that way: a WAIT that turns out never to
  ;; come back is closed with DELEG; one that does is closed with DONE.
  ;;
  ;; DELEG stays a done-type keyword for a reason beyond bookkeeping: the clock
  ;; on such an entry measures the *handover* -- the mails, the briefing --
  ;; while its EFFORT was an estimate of the whole job.  Comparing the two
  ;; would teach org-foresight that work takes a fraction of its estimate, so
  ;; `org-foresight-bias-abandoned-keywords' excludes it.
  (setq org-todo-keywords
        ;; `SDAY' is someday: put down on purpose, not forgotten.  It logs
        ;; its time like the other live states, because how long something has
        ;; been put down is the question the weekly review asks of it.
        ;; `org-foresight-parked-keywords' is what makes it cost nothing --
        ;; without that it would be work like any other, taking its estimate
        ;; out of every day it is not being done on.
        '((sequence "NEXT(n!)" "ONGO(o!)" "SDAY(s!)" "|" "DONE(d)" "CANCEL(c)")
          (sequence "WAIT(w!)" "|" "DELEG(e!)")))
  
  ;; Closing a task writes CLOSED and asks nothing.  A note on how it ended
  ;; is the exception rather than the rule, and C-c C-z (`org-add-note')
  ;; writes one when there is something to say.
  (setq org-log-done 'time
        org-treat-insert-todo-heading-as-state-change t)

  ;; Newest first.  What you want from a log you are reading rather than
  ;; writing is the last thing that happened, and having to scroll a year of
  ;; them to find it is the cost of the other order.  Applies to LOGBOOK state
  ;; and clock lines too, where it matters less -- those are read by machine.
  ;;
  ;; org-convect follows this for the notes on a horizon rung, and puts them
  ;; *below* the rung's prose rather than above it.  Org has no setting for
  ;; that: a rung's body is the standard the review is against, and a month of
  ;; passing thoughts read before reaching it buries the thing it is about.
  (setq org-log-states-order-reversed t)

  ;; One decision, spread over the three settings below and the advice after
  ;; them: *a record goes in the drawer, a sentence I wrote goes in the body.*
  ;;
  ;; `time' is how that decision is spelled for these three -- it means "write
  ;; it down and do not ask me anything", which is exactly what makes them
  ;; records rather than notes, and therefore what sends them to the drawer.
  ;; Org offers `note' here instead; taking it would move them to the body,
  ;; which is the same rule still holding rather than an exception to it.
  (setq org-log-redeadline 'time
        org-log-reschedule 'time
        org-log-refile     'time)

  ;; Org treats `org-log-into-drawer' as a standing preference: a drawer, or no
  ;; drawer.  There is no supported way to say "drawer for some kinds of log
  ;; entry and not others" -- the nearest thing, the LOG_INTO_DRAWER property,
  ;; is per heading rather than per kind.  So the value is recomputed before
  ;; every log entry instead, which is the one place this configuration goes
  ;; past what Org intends, and worth knowing two things about.
  ;;
  ;; It has to be `setq' rather than a binding: `org-add-log-setup' only
  ;; records what is about to happen and defers the writing to
  ;; `post-command-hook', so anything let-bound here is gone by the time
  ;; `org-store-log-note' reads it.
  ;;
  ;; And nothing sets a baseline, so removing the advice does not restore the
  ;; default -- it leaves the variable nil and there are no drawers at all.
  ;; This one line carries every drawer in the system.
  ;;
  ;; The test is Org's own.  `org-add-log-note' asks whether HOW is `time' or
  ;; `state', and stores the entry silently if it is; anything else stops to
  ;; take a sentence.  Reading the same field here means the rule cannot drift
  ;; from what actually happens, and cannot go stale when Org adds a purpose --
  ;; which is how the earlier version of this, a list of purposes, came to be
  ;; missing `done' and to file closing notes differently from every other note.
  (defun my/org-add-log-setup-into-drawer (&optional _purpose _state _prev-state how _extra)
    "Send this log entry to the drawer when it is a record, not a note.
Advises `org-add-log-setup', which runs before every log entry Org writes.
HOW is Org's own note-taking setting for the entry; see `org-add-log-note',
which stores the entry without asking when HOW is `time' or `state'."
    (setq org-log-into-drawer (and (memq how '(time state)) t)))

  (advice-add 'org-add-log-setup :before #'my/org-add-log-setup-into-drawer)

  ;; With the rule above, every sentence I write is on the no-drawer side, so
  ;; this is what keeps those sentences below the drawers rather than wedged
  ;; between the heading and its own properties.
  (setq org-log-state-notes-insert-after-drawers t)

  ;; Cookie
  (setq org-provide-todo-statistics t
        org-hierarchical-todo-statistics t
        org-track-ordered-property-with-tag t)

  ;; Tag 
  (setq org-tag-persistent-alist
        '((:startgroup . nil) ("self" . ?s) ("delegate" . ?d) (:endgroup . nil)
          (:startgroup . nil) ("mark" . ?m) (:endgroup . nil)))
  
  (setq org-tags-column -76
        org-agenda-tags-column -79
        org-use-tag-inheritance t
        org-tags-exclude-from-inheritance '("mark")
        org-agenda-use-tag-inheritance '(todo search timeline agenda)
        org-agenda-show-inherited-tags t
        org-tags-sort-function #'string<)
  
  ;; Archive
  ;;
  ;; An archived entry carries the tags it inherited, on itself, so that it
  ;; still reads as it did in the agenda once it is out of its parent.
  (setq org-archive-subtree-add-inherited-tags t)

  (defun my/org-archive-under-top-heading (f &rest args)
    "Archive a nested entry under a heading named after its top-level ancestor.

A top-level entry goes where `org-archive-location' says.  F and ARGS are
`org-archive-subtree' and its arguments."
    (let ((org-archive-location
           (if (> (org-outline-level) 1)
               (concat (car (split-string org-archive-location "::"))
                       "::* " (car (org-get-outline-path)))
             org-archive-location)))
      (apply f args)))

  (advice-add 'org-archive-subtree :around #'my/org-archive-under-top-heading)

  ;; Property
  ;;
  ;; `PLACE' is read from a day's own heading and, rarely, from a single entry
  ;; whose LOCATION does not say where the body has to be.  Both are typed
  ;; with `C-c C-x p', and a place is a closed set of names rather than free
  ;; text -- a misspelt one is not an error anywhere, it just quietly stops
  ;; producing a commute.  Global rather than a `#+PROPERTY:' line, so it also
  ;; holds in calendar.org, which org-calsync rewrites.  The names themselves
  ;; are `org-foresight-places' in my-app-org-agenda.el; kept here because
  ;; this is the one setq that owns allowed values, and splitting it is how
  ;; the later half gets silently dropped.
  (setq org-global-properties
        '(("EFFORT_ALL"       . "0:00 0:02 0:05 0:10 0:15 0:30 0:45 1:00 1:30 2:00")
          ("PLACE_ALL"        . "home gym office client")
          ("STYLE_ALL"        . "habit personal")
          ("COOKIE_DATA_ALL"  . "recursive")))
  
  (setq org-use-property-inheritance nil)

  ;; Column
  (setq org-columns-default-format
        " %1TODO %35ITEM %5CATEGORY %8ALLTAGS %1PRIORITY %5EFFORT{:} %5CLOCKSUM_T{:}")

  ;; Clock 
  (setq org-clock-out-when-done t
        org-clock-in-switch-to-state (lambda (state) (if state "ONGO"))
        org-clock-out-switch-to-state nil
        org-clock-history-length 10
        org-clock-goto-may-find-recent-task t
        org-clock-in-resume nil
        ;; The running clock, and not the history.  `t' saves both, and on
        ;; the next start Org visits the file of the running clock *and every
        ;; file the history mentions* -- measured here at 0.87s and three
        ;; buffers opened, on a local disk; the same over a synced drive is
        ;; the several seconds of `org-clock-persist' in the echo area at
        ;; startup.  `clock' keeps what the setting is for -- carrying on with
        ;; what you were doing -- and opens one file to do it.  The history
        ;; still builds up within a session; it is only not carried across.
        org-clock-persist 'clock
        org-clock-persist-query-save nil
        org-clock-idle-time 60
        ;; `org-clock-auto-clock-resolution' is not set here: it belongs to
        ;; `my/org-clock-obeys-the-row' below, which is where the reason for
        ;; its value is written down and where anything setting it back is
        ;; noticed.
        org-clock-continuously nil
        org-clock-clocked-in-display 'both
        org-clock-string-limit 0)
  
  (unless (eq org-clock-persist nil)
    (org-clock-persistence-insinuate))
  
  (setq org-clock-clocktable-default-properties
        '(:scope agenda :maxlevel 5 :lang "en" :block thisweek :step day)
        org-duration-format '((special . h:mm))) ;; Avoid incorrect sort: 1d 0:10 < 0:20
  
  ;; The clock is shown in the tab bar, by `tab-bar-format-global' --
  ;; see `tab-bar-format' in my-ui-tabs.el.

  ;; Clocking in acts on what was aimed at
  ;;
  ;; A defcustom rather than a comment beside a value, because the value looks
  ;; harmless and the reason it is not took three days to find.  A name can be
  ;; searched for, a docstring is read by `C-h v', and the watcher below says
  ;; something if the value it protects is ever set back.

  (defcustom my/org-clock-obeys-the-row t
    "When non-nil, clocking in acts on what was aimed at and nothing else.

Org offers to tidy up an unclosed clock at the moment you clock in, which is
`org-clock-auto-clock-resolution\=' -- and the tidying is not passive.
`org-clock-in\=' calls `org-resolve-clocks\=' before it looks at the entry
at all (org-clock.el:1410), and `org-clock-resolve\=' *jumps to* the entry
holding the unclosed clock (1163) and reads one character.  Its own prompt
says what that costs: \"using uppercase makes your final state to be CLOCKED
OUT\" -- so every lowercase answer leaves the clock running on the old entry.

The result is a keystroke that starts the clock on something you were not
looking at, from an agenda row that is perfectly correct.  It cannot be seen
by comparing the row with its marker, because nothing about the row is wrong;
and visiting the same row goes to the right place, because visiting never
passes through `org-clock-in\='.  That asymmetry is the whole tell.

Unclosed clocks do not go away, they are dealt with when they are the
subject: `Z\=' in the agenda is `org-resolve-clocks\=', `v c\=' audits the
day, and the idle check is a separate mechanism driven by
`org-clock-idle-time\=' (`org-resolve-clocks-if-idle\=', org-clock.el:1351)
which this does not touch."
    :type 'boolean
    :group 'org-clock
    :set (lambda (symbol value)
           (set-default symbol value)
           (when value (setq org-clock-auto-clock-resolution nil))))

  (defun my/org-clock--refuse-resolution (_symbol newval operation _where)
    "Refuse to let `org-clock-auto-clock-resolution\=' be turned back on.

A watcher that signals prevents the assignment, and preventing it is the
point.  A warning about this one arrives after the trap is armed again, in a
buffer nobody is looking at; the refusal arrives instead of the trap, and
names the way past itself.  Turning `my/org-clock-obeys-the-row\=' off is
that way, and reading why is what its docstring is for.

Only a plain set is refused.  Org binds the variable to nil around its own
resume (org-clock.el:3345), and a binding is not somebody changing their
mind."
    (when (and my/org-clock-obeys-the-row newval (eq operation 'set))
      (user-error
       (concat "Refusing to set `org-clock-auto-clock-resolution' to %S: it "
               "lets clocking in start the clock on an entry you were not "
               "looking at.  Set `my/org-clock-obeys-the-row' to nil first, "
               "and read its docstring for what that gives up")
       newval)))

  (add-variable-watcher 'org-clock-auto-clock-resolution
                        #'my/org-clock--refuse-resolution)

  ;; State and Clock
  (defvar my/org-inhibit-auto-clock-in nil
    "When non-nil, `my/org-clock-in-if-ongo' does not auto-clock-in.
Bound around `org-clock-in' (whose switch-to-state already clocks in) and
around the recursive parent-state promotion, so a single clock-in cannot
cascade into spurious clock-ins on ancestor tasks.")

  (defvar my/org-todo-cycle-commands
    '(org-todo org-agenda-todo org-shiftright org-shiftleft
               org-agenda-todo-nextset org-agenda-todo-previousset)
    "Commands that count as the user manually changing a TODO state.
Only these let `my/org-clock-in-if-ongo' auto-clock-in; extend as needed.")

  (defun my/org-parent-ongo-if-needed ()
    "If the current task is ONGO/WAIT/DONE/DELEG, update parent TODO to ONGO if it's NEXT."
    (when (member org-state '("ONGO" "WAIT" "DONE" "DELEG"))
      (save-excursion
        (when (org-up-heading-safe)
          (when (member (org-entry-get nil "TODO") '("NEXT"))
            ;; Promotion is a side effect, not a user clock request: never let
            ;; it auto-clock the ancestor.  The state change still re-fires this
            ;; hook, so promotion keeps cascading up the NEXT chain.
            (let ((my/org-inhibit-auto-clock-in t))
              (org-todo "ONGO")))))))

  (defun my/org-clock-in-if-ongo ()
    "Clock in when the user manually switches a task to ONGO.
Skipped during `org-clock-in' and parent promotion (guarded by
`my/org-inhibit-auto-clock-in'), and only for genuine user state-cycling
commands (`my/org-todo-cycle-commands'), so cascaded/automated ONGO
transitions never spawn a clock-in on a different task."
    (when (and (not my/org-inhibit-auto-clock-in)
               (memq this-command my/org-todo-cycle-commands)
               (equal org-state "ONGO")
               (not (equal org-clock-current-task (org-entry-get (point) "ITEM"))))
      (org-clock-in)))
  
  (my/add-hook
   (:hook org-after-todo-state-change-hook
          :func (lambda ()
                  (my/org-parent-ongo-if-needed)
                  (my/org-clock-in-if-ongo)))
   (:hook org-clock-in-prepare-hook
          :func (lambda ()
                  (unless (org-entry-get (point) "EFFORT")
                    (org-set-effort)))))
  
  (defun my/org-clock-in-continuously-reverse-by-prefix (f &optional select start-time)
    "Around advice on `org-clock-in': inhibit `my/org-clock-in-if-ongo' for the
whole call (`org-clock-in' already inserts the clock, and its
`org-clock-in-switch-to-state' fires `org-after-todo-state-change-hook',
which must not re-enter clock-in), and toggle `org-clock-continuously' when
called with C-u (prefix 64).

`funcall' and not `apply'.  A START-TIME is a time value, and a time value
is a list -- so `apply' spread it into two more arguments and `org-clock-in'
was called with three.  It never showed while the argument was nil, which is
every ordinary clock-in; it showed the moment anything passed a time, and
the things that pass one are resolving a clock left running when Emacs was
last killed, `org-clock-in-last', and `org-clock-in' re-entering itself
under `org-clock-continuously' -- which is the very prefix this advice is
here for."
    (let ((my/org-inhibit-auto-clock-in t))
      (if (equal select '(64))
          (let ((org-clock-continuously (not org-clock-continuously)))
            (funcall f nil start-time))
        (funcall f select start-time))))
  (advice-add 'org-clock-in :around #'my/org-clock-in-continuously-reverse-by-prefix)
  
  ;; Clock heading
  (defun my/org-clock-heading-get ()
    (org-entry-get org-clock-marker "ITEM"))
  
  (defun my/org-clock-heading-update ()
    (setq org-clock-heading
          (or (and org-clock-heading-function
                   (funcall org-clock-heading-function))
              (let ((text (nth 4 (org-heading-components))))
                (if text
                    (replace-regexp-in-string
                     "\\[\\[.*?\\]\\[\\(.*?\\)\\]\\]" "\\1" text)
                  "???")))))
  
  ;; Notification
  (defun my/org-show-notification-message (msg)
    (message "%s" msg))

  (setq org-show-notification-handler #'my/org-show-notification-message)
  
  ;; Capture support with Evil
  (defun my/org-capture-evil-setup ()
    (evil-append 1)
    (my/evil-ex-define-cmd-local "q[uit]" #'org-capture-kill)
    (my/evil-ex-define-cmd-local "wq" #'org-capture-finalize))
  
  (defun my/org-capture-update-clock-heading ()
    (when (marker-position org-clock-marker)
      (let ((org-clock-heading-function #'my/org-clock-heading-get))
        (my/org-clock-heading-update)
        (org-clock-update-mode-line))))

  (my/add-hook
   (:hook org-capture-mode-hook
          :func #'my/org-capture-evil-setup)
   (:hook org-capture-before-finalize-hook
          :func #'my/org-capture-update-clock-heading))

  ;; A few templates write a heading that is already in a state, as text, so no
  ;; state change fires and Org logs nothing about when the thing began.  The
  ;; line it would have written is spelled out instead -- derived from the
  ;; format Org would have used rather than copied out of a file once and left
  ;; to drift.  The alignment in those lines is not decorative: it is `%-12s'
  ;; padding, and hand-counting it is how it goes wrong.
  (defun my/org-state-log-line (state)
    "The LOGBOOK line Org writes when a heading first enters STATE.
For use inside `org-capture-templates'.  `%t' becomes `%U' rather than a
timestamp, so the capture expands it and the line carries the moment it was
written rather than the moment Emacs started."
    (concat "- " (org-replace-escapes
                  (cdr (assq 'state org-log-note-headings))
                  `(("%s" . ,(format "\"%s\"" state))
                    ("%S" . "")
                    ("%t" . "%U")))))

  (defun my/org-state-log-drawer (state)
    "A LOGBOOK drawer holding STATE's opening line, for a capture template.
The drawer name is written out rather than read from `org-log-into-drawer',
whose value at any moment belongs to the last log entry Org wrote (see
`my/org-add-log-setup-into-drawer') and says nothing about this one."
    (concat ":LOGBOOK:\n" (my/org-state-log-line state) "\n:END:"))

  ;; Two kinds of template live here, distinguished by capture type rather than
  ;; by key: `entry' ones create a subject, while `item' ones append a note to
  ;; a subject that already exists.  The `item' ones are the cheap, high-frequency half -- use them
  ;; freely.  C-c C-z (`org-add-note') is the same act performed in place; the
  ;; templates here exist for adding to a subject you are *not* looking at.
  (setq org-capture-templates
        `(;; The way in.  A heading under today and nothing else -- no state,
          ;; no date, no note -- because deciding what a thing is happens after
          ;; it has been caught, not during.  `:jump-to-captured' lands you on
          ;; it, so `C-c C-t' makes it a task, `C-c C-s' dates it and `C-c C-z'
          ;; says more; each of those fires the real machinery and logs itself,
          ;; which is why there is no template here that writes a state.
          ("i" "inbox" entry (file+olp+datetree my/org-journal-file)
           "* %?\n"
           :jump-to-captured t)
          ;; The one that exists because it touches the clock, which the inbox
          ;; cannot do after the fact -- by the time you have caught the thing,
          ;; the moment it started is gone.  It clocks in on what it captures
          ;; and gives the clock back to whatever it took it from.
          ;;
          ;; Simply moving to new work needs no template of its own: catch it
          ;; in the inbox and cycle it to ONGO, which clocks in
          ;; (`org-clock-in-switch-to-state' and `my/org-clock-in-if-ongo')
          ;; and leaves the clock there, because nothing was interrupted.
          ;; That route is the better one wherever it works -- a real state
          ;; change fires, so Org writes the LOGBOOK line itself instead of a
          ;; template spelling out what Org would have written.  An interrupt
          ;; cannot go that way: the clock has to come back, and only
          ;; `:clock-resume' knows where it came from.
          ;;
          ;; This is also the one that asks which area the work belongs to,
          ;; and the inbox is the one that must not.  Catching and deciding are
          ;; different acts: the inbox exists so that something can be caught
          ;; before it is understood, and a prompt there would make catching
          ;; cost a decision.  Here the work is starting now, so the answer is
          ;; already known -- and clocked hours are what
          ;; `org-convect-unclaimed-time' reads.  An entry with no area has its
          ;; hours reported as unattributed, which is the finding rather than a
          ;; gap in it.
          ;;
          ;; The candidates are the areas that actually exist, so work cannot
          ;; be filed against a responsibility nobody has claimed.  Anything
          ;; caught in the inbox gets its area later, with
          ;; `org-convect-set-area'.
          ;;
          ;; `:FORESIGHT_SURGE:' is what org-foresight depends on: it marks work
          ;; as having arrived rather than been planned, and its value is when it
          ;; arrived -- which is what decides when it stops counting as
          ;; unplanned.  A date of its own on any later day means the work has
          ;; been taken in hand, and from then it is ordinary promised work.
          ("t" "interrupt task" entry (file+olp+datetree my/org-journal-file)
           ;; Capture writes the heading rather than calling `org-todo', so no
           ;; state change fires and nothing logs when the task began.  The
           ;; line Org would have written is put there instead.
           ,(concat "* ONGO %?\n"
                    ":PROPERTIES:\n"
                    ":CONVECT_AREA: %(org-convect-read-area)\n"
                    ":FORESIGHT_SURGE: %U\n:END:\n"
                    (my/org-state-log-drawer "ONGO"))
           :clock-in t :clock-resume t)
          ;; Note onto the task being clocked.  The `clock' target leaves
          ;; `:target-entry-p' at its default t, so the item joins the note list
          ;; in that entry's own body and never reaches into its children.
          ("c" "note on clocked task" item (clock)
           ,(concat my/org-note-prefix "Annotation %a\n  %?")
           :jump-to-captured t)
          ;; Note onto a node chosen by name.  A kind of node (a person, a meeting) is narrowed to by
          ;; typing its tag, which the candidates show.  Anything that later
          ;; deserves to be looked up on its own (a 1on1 worth scheduling
          ;; follow-ups against) gets promoted to a headline then, not now.
          ("n" "note on a node" item (function my/org-roam-node-log-target)
           ,my/org-node-note-template)
          ;; ACT.  A choice point: what showed up, what it pulled me into, and
          ;; what the value asked for instead.  Only what can be enumerated is
          ;; prompted for -- the three sentences are labelled and left to be
          ;; typed, because a form that asks six questions in a row is a form
          ;; nobody fills in at the moment it is needed.
          ;;
          ;; It is filed as a child of the rung it is about, chosen by
          ;; completion over the ladder, so no property has to name the value:
          ;; the parent says it.  What used to be a fixed list of life domains
          ;; is now whatever has actually been declared, which means a value
          ;; cannot be practised until it has been written down.
          ;;
          ;; The two numbers are the ones ACT actually works on.  Struggle is
          ;; how hard I fought the feeling, not how strong it was: intensity is
          ;; deliberately not recorded, because tracking it invites wanting it
          ;; lower, which is the trap the whole practice is about.  And what
          ;; came of it is `towards' or `away' -- workability, the only test
          ;; ACT applies to an action.
          ("a" "ACT: choice point" entry (function org-convect-act-target)
           ,(concat "* %^{Situation}\n"
                    ":PROPERTIES:\n"
                    ":CREATED:      %U\n"
                    ":ACT_STRUGGLE: %^{Struggle|0|1|2|3|4|5|6|7|8|9|10}\n"
                    ":ACT_MOVE:     %^{Moved|towards|partly|away}\n"
                    ":END:\n"
                    "- what pulled :: %?\n"
                    "- away :: \n"
                    "- towards :: \n"))))

  ;; Handing work over.  There is no capture template for it: cycling into
  ;; WAIT is the act, wherever it happens, and this asks the one question
  ;; that goes with it.  Who has the work is written in the heading itself
  ;; ("田中: 見積もりの返事"), where the agenda and a text search both see it.
  ;;
  ;; It belongs to Org rather than to the agenda -- `org-after-todo-state-change-hook'
  ;; fires wherever the state is cycled -- and living beside the agenda meant it
  ;; did not exist until the agenda had been opened at least once.
  (defun my/org-wait-ask-followup ()
    "Ask when to check back on work that has just become WAIT.

Runs from `org-after-todo-state-change-hook\='.  Only WAIT asks: it is
coming back to me, so it needs a day to ask about it.  DELEG asks nothing --
it is not coming back, and a follow-up date on work I am no longer
answerable for is a reminder to chase something that is not mine.

The answer becomes SCHEDULED, set with logging suppressed so it does not
interleave with the pending state-change entry.  No-op when
non-interactive, so scripted state changes (and capture, which writes the
state as text without a state change) are unaffected."
    (when (and (equal org-state "WAIT") (not noninteractive))
      ;; Org tells the caller a time was typed through these, and only when
      ;; they are bound where the call is: their `defvar' in org.el makes
      ;; them special in org.el alone.  Unbound here, "5pm" parses and is
      ;; then dropped on the way out, and the prompt looks like it did not
      ;; understand.
      (let ((followup (let (org-time-was-given org-end-time-was-given)
                        (org-read-date nil nil nil "When to ask"))))
        (unless (string-empty-p followup)
          (let ((org-log-reschedule nil))
            (org-schedule nil followup))))))

  (add-hook 'org-after-todo-state-change-hook #'my/org-wait-ask-followup)
  
  ;; Which link types Org teaches itself, which is also which programs it
  ;; loads to do it.  The default list is eleven handlers and it is the
  ;; expensive thing about opening the first Org file of a session: `ol-gnus'
  ;; brings Gnus and with it nnimap, nnmail, message, sendmail, smime and the
  ;; mm- and mml- families; `ol-eww' brings eww, shr and the url stack;
  ;; `ol-docview' brings doc-view, image-mode and exif.  Eighty-one libraries,
  ;; measured, for link types nothing here writes.
  ;;
  ;; What is left is what has somewhere to go.  `ol-info' because Info is
  ;; already here; `ol-doi' because it costs one small library.  PDFs are not
  ;; missing from this list: `docview:' addresses a page of a document opened
  ;; in `doc-view-mode', and no PDF is read inside Emacs here.  A PDF is
  ;; linked as a `file:', which opens in the browser; a place inside one has
  ;; no link type here.
  (setq org-modules '(ol-doi ol-info))

  ;; Every `org-mode' activation rebuilds the menu bar's "File List for
  ;; Agenda", and building it stats every agenda file -- a hundred of them,
  ;; through a link into OneDrive, is 40-110 ms each time.  It is paid by
  ;; every buffer that turns on Org: the files, capture, the *Org Note*
  ;; buffer.  The menu is never opened here, so it is never built.
  (advice-add 'org-install-agenda-files-menu :override #'ignore)

  ;; Babel
  ;;
  ;; `org-babel-do-load-languages' requires each backend as it is told about
  ;; it, and nothing requires one later: `org-babel-execute-src-block' looks
  ;; `org-babel-execute:LANG' up as a function and gives up if it is not
  ;; there.  So the list is set directly and the require happens at the one
  ;; moment it is needed, which for a language used a few times a year is not
  ;; every startup.
  (setq org-babel-load-languages '((emacs-lisp . t)))

  (defun my/org-babel-require-backend (&rest _)
    "Load the backend for the source block at point, if it is not loaded."
    (when-let* ((lang (car (ignore-errors (org-babel-get-src-block-info 'no-eval))))
                (fn (intern (concat "org-babel-execute:" lang))))
      (unless (fboundp fn)
        (require (intern (concat "ob-" lang)) nil t))))

  (advice-add 'org-babel-execute-src-block :before #'my/org-babel-require-backend)
  
  ;; `org-confirm-babel-evaluate' stays at its default, asking before every
  ;; block runs -- on C-c C-c and on export alike.  A block is code in
  ;; whatever language its header names, and a file can come from anywhere.
  (setq org-src-window-setup 'current-window)
  
  (add-hook 'org-babel-after-execute-hook #'org-display-inline-images)
  
  ;; Export
  (setq org-export-preserve-breaks nil)

  ;; Shorten
  (defun my/org-shorten-string (s maxlength)
    "Shorten S to MAXLENGTH using string-width (multi-byte safe)."
    (if (<= (string-width s) maxlength)
        s
      (concat (truncate-string-to-width s (max (- maxlength 1) 0) 0) ".")))
  
  (advice-add 'org-shorten-string :override #'my/org-shorten-string))

(use-package org-colview
  :straight nil
  :after (evil org org-agenda)
  :config
  (my/define-key
   (:map org-columns-map :key "g" (lookup-key evil-motion-state-map "g"))))

(use-package org-habit
  ;; Waits on the agenda rather than on Org, because the agenda is the only
  ;; place a habit is drawn -- and because org-habit.el requires org-agenda at
  ;; its top level, so waiting on Org instead pulled the whole agenda into
  ;; every startup.
  :straight nil
  :after org-agenda
  :config
  (setq org-habit-graph-column 50
        org-habit-following-days 7
        org-habit-preceding-days 21
        org-habit-show-habits-only-for-today nil
        org-habit-show-all-today nil))

(use-package org-indent
  :straight nil
  :after org
  :diminish org-indent-mode)

(use-package org-attach
  :straight nil
  :after org
  :config
  ;; memex's central store is its directory-local `org-attach-id-dir', set
  ;; with memex's other directory-local variables in `org''s `:init'.

  ;; Expose screenshot capture as an entry in the `org-attach' dispatcher
  ;; (C-c C-a) rather than a standalone key.  `my/org-attach-screenshot' is a
  ;; forward reference here; the dispatcher only calls it when invoked.
  (add-to-list 'org-attach-commands
               '((?p) my/org-attach-screenshot
                 "Attach a picture, copied or captured"))

  (defconst my/org-attach-screenshot-timestamp-format "%Y-%m-%dT%H-%M-%S-"
    "`format-time-string' spec used as the attached PNG filename prefix.")

  (defconst my/org-attach-screenshot-wait 60
    "Seconds to wait for a snip, where the snipper answers by clipboard.")

  (defvar my/org-attach-origin nil
    "Where point was when the `org-attach' dispatcher was called.")

  (defun my/org-attach--remember-origin (fn &rest args)
    "Call FN with `my/org-attach-origin' holding the caller's position.

`org-attach' runs `org-back-to-heading-or-point-min' before it executes
the command a key selects, and does so outside the `save-excursion' that
wraps the prompt.  A command that inserts at point therefore inserts into
the headline, however far down the entry the cursor was.  The dispatcher
is the last place the caller's position still exists."
    (let ((my/org-attach-origin (and (derived-mode-p 'org-mode)
                                     (point-marker))))
      (unwind-protect (apply fn args)
        (when (markerp my/org-attach-origin)
          (set-marker my/org-attach-origin nil)))))

  (advice-add 'org-attach :around #'my/org-attach--remember-origin)

  ;; Two ways a picture arrives, and the same key for both.
  ;;
  ;; It is either already copied -- from a browser, from a chat, from the snip
  ;; taken a moment ago -- or it is still on the screen.  Asking the clipboard
  ;; first costs nothing when it is empty and saves the whole gesture when it
  ;; is not, so that is the order: take what is there, and reach for the
  ;; screen only when nothing is.
  ;;
  ;; Which also settles what the two platforms used to disagree about.  The
  ;; Windows side pasted and the macOS side selected a region, so one key did
  ;; different things depending on the machine.  Now each does both.

  (defconst my/org-attach-clipboard-applescript
    (mapconcat
     #'identity
     '("on run argv"
       "  try"
       "    set png to the clipboard as «class PNGf»"
       "  on error"
       "    return"
       "  end try"
       "  set fh to open for access (POSIX file (item 1 of argv)) with write permission"
       "  set eof fh to 0"
       "  write png to fh"
       "  close access fh"
       "end run")
     "\n")
    "Write the clipboard's picture to the file named by the first argument.

Coercing to PNG is what asks the question: the clipboard answers with a
picture whatever form it is holding -- the TIFF a screenshot leaves, the PNG
a browser copies -- and errors when it holds none, which is the case that has
to be told apart.  Doing it here rather than through `pngpaste' keeps the
command working on a Mac with nothing installed on it.")

  (defun my/org-attach-screenshot--have (target)
    "Return non-nil when TARGET exists and is not empty."
    (when-let* ((attrs (file-attributes target)))
      (> (file-attribute-size attrs) 0)))

  (defun my/org-attach-screenshot--clipboard (target)
    "Write the picture on the clipboard to TARGET.
Return non-nil when there was one to write."
    (pcase system-type
      ('windows-nt
       (let ((script (locate-file "save-clipboard-image" exec-path '(".ps1"))))
         (unless script
           (user-error "save-clipboard-image.ps1 not found on exec-path"))
         ;; It reports an empty clipboard on stdout and exits zero all the
         ;; same, so the file is the answer -- here and on the other platform.
         (call-process "powershell" nil nil nil
                       "-NoProfile" "-ExecutionPolicy" "Bypass"
                       "-File" script "-OutputPath" target)))
      ('darwin
       (call-process "osascript" nil nil nil
                     "-e" my/org-attach-clipboard-applescript target)))
    (my/org-attach-screenshot--have target))

  (defun my/org-attach-screenshot--screen (target)
    "Ask for a region of the screen and write it to TARGET.
Return non-nil when one was taken."
    (pcase system-type
      ('darwin
       (call-process "screencapture" nil nil nil "-i" target))
      ('windows-nt
       ;; The snipping tool hands its result to the clipboard rather than to a
       ;; file, so the waiting happens inside the one PowerShell that will
       ;; read it, rather than in a poll from here that would pay for a
       ;; process per glance.
       (let ((script (locate-file "save-clipboard-image" exec-path '(".ps1"))))
         (unless script
           (user-error "save-clipboard-image.ps1 not found on exec-path"))
         (call-process
          "powershell" nil nil nil "-NoProfile" "-ExecutionPolicy" "Bypass"
          "-Command"
          (format (concat "Add-Type -AssemblyName System.Windows.Forms; "
                          "Start-Process 'ms-screenclip:'; "
                          "$deadline = (Get-Date).AddSeconds(%d); "
                          "while ((Get-Date) -lt $deadline) { "
                          "Start-Sleep -Milliseconds 300; "
                          "if ([System.Windows.Forms.Clipboard]::GetImage()) { break } "
                          "}; "
                          "& '%s' -OutputPath '%s'")
                  my/org-attach-screenshot-wait script target))))
      (_
       (user-error "No screenshot backend for system-type %s" system-type)))
    (my/org-attach-screenshot--have target))

  (defun my/org-attach-screenshot--capture (target)
    "Put a picture at TARGET: the copied one, or one taken off the screen."
    (or (my/org-attach-screenshot--clipboard target)
        (my/org-attach-screenshot--screen target)
        (user-error "Nothing was copied, and nothing was captured")))

  (defun my/org-attach-screenshot ()
    "Attach a picture to the current Org node: the copied one, or a new one.

Takes whatever picture is on the clipboard.  With none there, asks for a
region of the screen instead and takes that.

Writes into the attach directory itself.  Handing the file to
`org-attach-attach' with method \='none instead, which is the usual route,
asks whether to overwrite a file already at its destination -- and
answering yes deletes it without putting anything back."
    (interactive)
    (unless (derived-mode-p 'org-mode)
      (user-error "Not in an Org buffer"))
    ;; Where the cursor was, which is not where point is: `org-attach' has
    ;; already moved point to the headline.  A marker and not a number,
    ;; because `org-id-get-create' writes a property drawer above it and the
    ;; link still has to land on the character the cursor was on.
    (let ((origin (copy-marker (if (and (markerp my/org-attach-origin)
                                        (eq (marker-buffer my/org-attach-origin)
                                            (current-buffer)))
                                   (marker-position my/org-attach-origin)
                                 (point)))))
      (org-id-get-create)
      (let* ((attach-dir (org-attach-dir 'get-create))
             (basename (concat (format-time-string
                                my/org-attach-screenshot-timestamp-format)
                               (make-temp-name "")
                               ".png"))
             (target (expand-file-name basename attach-dir)))
        (my/org-attach-screenshot--capture target)
        (org-attach-tag)
        (run-hook-with-args 'org-attach-after-change-hook attach-dir)
        (goto-char origin)
        (set-marker origin nil)
        (if (org-at-heading-p)
            ;; The cursor on a headline means the entry, not its title: a
            ;; link put in a headline becomes part of the headline.  It goes
            ;; below the drawers instead, on a line of its own.
            (progn
              (org-end-of-meta-data t)
              (unless (bolp) (insert "\n"))
              (save-excursion (insert "\n")))
          ;; Insert to the right of the character under the (block) cursor, so
          ;; placing the cursor on the last glyph appends at end of line.
          (unless (eolp) (forward-char 1)))
        (insert (format "[[attachment:%s]]" (org-link-escape basename)))
        (org-display-inline-images)))))

(use-package calendar
  ;; Drawn by the agenda, by the diary, or by `M-x calendar', and by nothing
  ;; at startup.  Everything below is read when the calendar is drawn, which
  ;; is after this has loaded.
  :defer t
  :config
  (add-hook 'calendar-today-visible-hook #'calendar-mark-today)

  (setq calendar-intermonth-text
        '(propertize
          (format "%02d"
                  (car
                   (calendar-iso-from-absolute
                    (calendar-absolute-from-gregorian
                     (list month (- day (1- calendar-week-start-day)) year)))))
          'font-lock-face 'my/calendar-iso-week-header)))

(use-package org-roam
  ;; Reached by command, so loaded by one.  The keys are bound at startup and
  ;; straight's autoloads carry them into the right file -- which for the
  ;; dailies is org-roam-dailies.el, not org-roam.el, so `:commands' is
  ;; deliberately absent: use-package would generate autoloads naming the
  ;; wrong file and overwrite the correct ones.
  ;;
  ;; What waits with it is `org-roam-db-autosync-mode', in `:config'.  Until
  ;; the first org-roam command of a session, saving a note does not update the
  ;; database; `M-x org-roam-db-sync' repairs that, and every command that
  ;; reads the database loads org-roam first and so turns the mode on.
  :defer t
  :init
  (setq org-roam-v2-ack t)

  (my/define-key
   (:map global-map
         :prefix "C-c"
         :key
         "f" #'org-roam-node-find
         "j" #'org-roam-dailies-goto-today
         "z" #'org-roam-dailies-capture-today)
   (:map global-map
         :prefix "C-c n"
         :key
         "l" #'org-roam-buffer-toggle
         "f" #'org-roam-node-find
         "g" #'org-id-get-create
         "c" #'org-roam-capture
         "j" #'org-roam-dailies-goto-today
         "z" #'org-roam-dailies-capture-today
         "i" #'org-roam-node-insert
         "t" #'org-roam-tag-add
         "A" #'org-roam-alias-add
         "R" #'org-roam-ref-add)
   (:map org-mode-map
         :after org
         :prefix "C-c n"
         :key
         "r" #'org-roam-refile)
   ;; Page through *existing* dailies (gaps skipped); `goto-yesterday'/`-tomorrow'
   ;; instead step a fixed calendar day and create the note if missing.
   (:map org-mode-map
         :after org
         :state normal motion
         :key
         "]d" #'org-roam-dailies-goto-next-note
         "[d" #'org-roam-dailies-goto-previous-note))
  :config
  ;; `org-roam-db-location' is left to no-littering (var/org/org-roam.db).
  ;; The db is a regenerable cache of the .org files, so it stays machine-local
  ;; and out of the synced notes dir; only the .org files (and data/) sync.
  (setq org-roam-directory (file-truename org-directory)
        ;; Matched against the path from memex, which has no leading slash
        ;; to anchor on.  Case aside, as `case-fold-search' leaves it.
        org-roam-file-exclude-regexp
        (list (concat "\\`" (regexp-opt my/org-unlisted-directories) "/"))
        org-roam-completion-everywhere t
        ;; .txt for the notes that are Org by their first line; the advice
        ;; below turns the other .txt files away.
        org-roam-file-extensions '("org" "txt"))

  (defun my/org-roam-file-org-p (&optional file)
    "Non-nil unless FILE, or the current buffer's, is a .txt that is not Org.
A file not on disk is judged by the buffer visiting it.  With no buffer
either it passes: it is the old name of a file just renamed, which
org-roam asks about to take it out of the database."
    (let ((file (or file (buffer-file-name (buffer-base-buffer)))))
      (if (file-exists-p file)
          ;; org-roam also reads encrypted notes, .org.gpg and .org.age.
          (or (not (string-match-p "\\.txt\\(?:\\.gpg\\|\\.age\\)?\\'" file))
              (my/org-file-p file))
        (let ((buffer (get-file-buffer file)))
          (or (null buffer)
              (string-match-p "\\.org\\'" file)
              (with-current-buffer buffer (derived-mode-p 'org-mode)))))))
  (advice-add 'org-roam-file-p :after-while #'my/org-roam-file-org-p)

  ;; Show tags alongside the title in `org-roam-node-find', so nodes are
  ;; discoverable and filterable by tag instead of by filename alone.
  (setq org-roam-node-display-template
        (concat "${title:*} " (propertize "${tags:30}" 'face 'org-tag)))

  (org-roam-db-autosync-mode)

  (defun my/org-roam-node-log-target ()
    "Capture target: the `my/org-log-heading' subtree of a node chosen by name.
Creates the heading when the node does not have it yet, so any node can
receive notes without being prepared for them in advance."
    (require 'org-roam)
    (let* ((node (org-roam-node-read nil nil nil t "Log on: "))
           (file (org-roam-node-file node)))
      (unless (and file (file-exists-p file))
        (user-error "No node selected"))
      (set-buffer (org-capture-target-buffer file))
      (widen)
      (goto-char (point-min))
      ;; Leave point ON the heading rather than inside it.  `org-capture' reads
      ;; `org-at-heading-p' here to set `:target-entry-p', which is what confines
      ;; an `item' to this entry's own body -- and what lets an `entry' template
      ;; file itself as a child, should one ever target this.
      (unless (re-search-forward
               (format "^\\* %s[ \t]*$" (regexp-quote my/org-log-heading)) nil t)
        (goto-char (point-max))
        (unless (bolp) (insert "\n"))
        (insert "* " my/org-log-heading))
      (goto-char (line-beginning-position))))

  ;; These templates create *nodes*; they are what `org-roam-capture' and
  ;; `org-roam-node-find' offer when a title does not resolve to an existing
  ;; node.  Appending to a node that already exists is a separate act, handled
  ;; by the org-capture "n" template -- org-roam's `:target' has no
  ;; `function' type, and choosing an existing entry to add to is org-capture's
  ;; job.
  ;;
  ;; No tag prompt: forcing a tag at creation time is friction paid on every
  ;; note, and an empty answer leaves a bare `#+filetags:' line behind.  Tags
  ;; are added later, once a note has enough shape to deserve one, with
  ;; `org-roam-tag-add' (C-c n t) -- and a tag is all a kind of node is.

  (setq org-roam-capture-templates
        `(("d" "default" plain "%?"
           :target (file+head "%<%Y-%m-%d-%H-%M-%S>-${slug}.org"
                              "#+title: ${title}\n")
           :unnarrowed t)))

  ;; Daily notes -- fragments, feelings, what someone said -- live under
  ;; daily/ but share the single central attachment store (see
  ;; `org-attach-id-dir'), so promoting a daily entry to a standalone note
  ;; keeps its `attachment:' links valid.
  (setq org-roam-dailies-directory "daily/")

  ;; The pressure-free half of the time axis.  journal.org feeds the agenda and
  ;; the clock reports, so an entry there is a commitment; here nothing is, which
  ;; is the point -- fragments, questions and moods go in without deserving to.
  ;; What grows gets promoted afterwards, with `org-roam-refile' or `org-refile'.
  ;;
  ;; `file+head+olp' creates the file, its ID, its title and the log heading on
  ;; its own (see `org-roam-capture-find-or-create-olp'), so notes land in the
  ;; same place C-c c g puts them with no target function of our own.
  (setq org-roam-dailies-capture-templates
        `(("d" "subject in today" entry "* %?"
           :target (file+head "%<%Y-%m-%d>.org" ,my/org-daily-head))
          ("n" "note" item ,my/org-note-template
           :target (file+head+olp "%<%Y-%m-%d>.org" ,my/org-daily-head
                                  (,my/org-log-heading)))))
  ;; There was a third template here that recorded a mood on a five-point
  ;; scale.  It went unused for six years, and by the time ACT arrived it was
  ;; also pointing the wrong way: a scale becomes a series, and a series
  ;; invites wanting the number to improve -- which is the struggle ACT is
  ;; about, not a record of it.  Naming what showed up still happens, in the
  ;; `what pulled' line of a choice point, where it sits beside what was
  ;; actually done about it.  A plain note ("n") takes anything else.

  ;; Display behavior
  (add-to-list 'display-buffer-alist
               '("\\*org-roam\\*"
                 (display-buffer-in-direction)
                 (direction . right)
                 (window-width . 0.33)
                 (window-height . fit-window-to-buffer))))

;; org-dock: one heading taken out of its file into a copy of its own, with
;; everything under it, to be written in -- by me, or by Claude -- and
;; written back on C-c C-c.  While it is out the heading cannot change in
;; its file, so asking Claude to work on it can change nothing else.  The
;; place org-moor's noter writes in.
(use-package org-dock
  :straight (org-dock :host github :repo "yoshzucker/org-dock"
                      :files ("*.el"))
  :defer t
  :commands (org-dock)
  :init
  ;; `C-c d', for dock: in Org only, on the heading point is in.
  (my/define-key
   (:map org-mode-map
         :after org
         :prefix "C-c"
         :key
         "d" #'org-dock))

  ;; The copies in var/, outside memex and outside any repository.  org-roam
  ;; reads every .org file under memex, and a copy carries its heading's
  ;; ids, so in memex it would be the heading a second time.
  (setq org-dock-directory (no-littering-expand-var-file-name "org-dock/"))

  ;; Claude starts at the root of the heading's project -- memex, or a
  ;; document's directory -- and is let into the copies as well, which are
  ;; outside it.  Made now, since Claude is told of it as it starts, which
  ;; may be before any heading has been taken out.  The path is quoted for
  ;; a POSIX shell, which on Windows is how my-app-agent.el splits the
  ;; command line too.
  (make-directory org-dock-directory t)
  (with-eval-after-load 'claude-code-ide
    (setq claude-code-ide-cli-extra-flags
          (string-trim
           (concat claude-code-ide-cli-extra-flags " --add-dir "
                   (shell-quote-argument (expand-file-name org-dock-directory) t)))))
  :config
  ;; The functions that ask Claude are in my-app-agent.el.
  (setq org-dock-agent-function #'my/org-dock-claude)

  ;; The list of copies is a tabulated list, which evil-collection puts in
  ;; normal state, where RET is `evil-ret' and = `evil-indent'.  It sits in
  ;; motion state, with RET and = given back and drawing again on `gr'.
  (evil-set-initial-state 'org-dock-list-mode 'motion)
  (my/define-key
   (:map org-dock-list-mode-map
         :state motion
         :key
         "RET" #'org-dock-list-open
         "=" #'org-dock-list-diff
         "gr" #'revert-buffer)))

;; org-moor: what arrives in pieces -- a chat, a mail's attachment, a link
;; to a shared drive, a manual -- taken into memex and tied to a heading,
;; and the way back to it.  Each source is a directory of memex/sources/
;; (the package's default), its copy and its record, beside the notes so
;; they travel together.  A heading points to a source with a `moor:'
;; link; no heading has to be a source's.
(use-package org-moor
  :straight (org-moor :host github :repo "yoshzucker/org-moor"
                      :files ("*.el" ("script" "script/*")))
  ;; Every command is autoloaded by the package itself.
  :defer t
  ;; With point on a `moor:' link, the echo area says whether its source
  ;; has a copy -- or only its origin, which following the link would
  ;; open -- and how, when and from where it was taken.
  :hook (org-mode . org-moor-eldoc-setup)
  :init
  ;; A prefix of its own.
  ;;
  ;; `c' takes the clipboard -- a message's text, or a screenshot -- as a
  ;; source: at point in Org, with `C-u' (or from outside Org) under a
  ;; heading picked from the refile targets.  `f' and `w' take a file and a
  ;; web page the same way: the source into memex/sources/, and a link to
  ;; it, named by its title, on a line of its own here.  `j' goes back to
  ;; anything taken.  In Dired, `f' takes the file at point.  A link to a
  ;; source already taken is Org's own `C-c C-l', `moor:', by its title.
  ;;
  ;; `s' lists what piled up in Downloads and the desktop as one Dired
  ;; buffer, newest first, and TAB opens a subdirectory there as anywhere.
  ;; `p' puts the file at point (or the marked ones) in a directory of
  ;; mine, picked or made; `P' also takes it from there, as a copy, since
  ;; directories get renamed and Org should not be pointing into them.
  ;;
  ;; `n', on a heading, reads a source it links to beside it -- a PDF or a
  ;; text, read-only -- with the heading taken out by org-dock on the right,
  ;; where `i' notes the page, or the line, and the selection; `q' writes
  ;; the heading back and puts the windows back.  `i' here does the same
  ;; from a copy opened by following a link.  `o', on a heading, opens a
  ;; source's copy, `C-u' its origin.  `t' gives a source another title,
  ;; since its record is out of the way, and `r' renames its copy -- a
  ;; download a second time named with " (1)" by Windows, the number
  ;; offered away.  `x' lists the copies largest first, to choose which
  ;; to let go.
  ;;
  ;; `k', on a heading (or above the first, for the whole file), keeps
  ;; the copies its sources are still without -- what an agent took and
  ;; could not keep without coming in front of me -- when it suits me, as
  ;; before leaving my seat.  `l' signs in to a site whose page came back
  ;; as a sign-in page, in the browser org-moor saves pages with, and then
  ;; offers to keep what was waiting for it.
  ;;
  ;; Each key is named for which-key, which shows the names when a key
  ;; after `C-c m' is slow in coming.  Lowercase takes, writes or goes;
  ;; uppercase is the same act carried one step further.
  ;; What is taken goes to any note, not only the files with tasks that
  ;; `org-refile-targets' reaches through `org-agenda-files': every Org file
  ;; in memex, as org-roam sees them, without `my/org-unlisted-directories'.
  (defun my/org-moor-take-files ()
    "Every note in `org-directory', for `org-moor-take-targets'."
    (seq-remove #'my/org-agenda-file-excluded-p
                (my/org-files-under
                 org-directory
                 (lambda (d)
                   (not (my/org-unlisted-file-p (file-name-as-directory d)))))))
  (setq org-moor-take-targets
        '((nil :maxlevel . 6)
          (my/org-moor-take-files :maxlevel . 6)))

  (my/define-key
   (:map global-map
         :prefix "C-c m"
         :key
         "c" #'org-moor-take-clipboard
         "f" #'org-moor-take-file
         "w" #'org-moor-take-url
         "j" #'org-moor-jump
         "s" #'org-moor-sweep
         "p" #'org-moor-put-away
         "P" #'org-moor-put-away-and-take
         "n" #'org-moor-noter
         "i" #'org-moor-insert-place
         "o" #'org-moor-open-replica
         "O" #'org-moor-open-origin
         "y" #'org-moor-clip-origin
         "t" #'org-moor-set-title
         "r" #'org-moor-rename-replica
         "x" #'org-moor-prune
         "k" #'org-moor-keep-replica
         "a" #'org-moor-awaiting
         "q" #'org-moor-insert-quote
         "M" #'org-moor-open-machine-readable
         :desc
         "" "moor"
         "c" "take clipboard"
         "f" "take file"
         "w" "take web page"
         "j" "jump back"
         "s" "sweep downloads"
         "p" "put away"
         "P" "put away + take"
         "n" "read beside heading"
         "i" "note this place"
         "o" "open source"
         "O" "open origin"
         "y" "clip origin"
         "t" "retitle source"
         "r" "rename copy"
         "x" "prune copies"
         "k" "keep missing copies"
         "a" "copies to save"
         "q" "quote clipboard"
         "M" "open machine readable"))

  ;; The hotkey for the document in front (Ctrl+Alt+M, control+option+m)
  ;; runs the package's front script, which hands emacsclient an
  ;; `org-protocol://moor?...' URL.  Nothing registers the scheme with the
  ;; system, and there is no bookmarklet: no web page can open it, only
  ;; what can reach this server, which could already run anything here.
  ;; Without org-protocol loaded the URL is visited as a file name, so it
  ;; is loaded by the first emacsclient call that carries one -- loading it
  ;; at startup would bring Org with it -- and the call is then made again,
  ;; through the advice org-protocol has just put on `server-visit-files'.
  ;; The handler is registered the moment it loads.
  (with-eval-after-load 'org-protocol
    (org-moor-protocol-setup))
  (defun my/org-protocol-on-demand (fn files &rest args)
    "Load org-protocol for the first FILES that need it, then visit them."
    (if (and (not (featurep 'org-protocol))
             (seq-some (lambda (f) (string-match-p "org-protocol:/" (car f)))
                       files))
        (progn (require 'org-protocol)
               (apply #'server-visit-files files args))
      (apply fn files args)))
  (advice-add 'server-visit-files :around #'my/org-protocol-on-demand)
  :config
  ;; A source taken by its file's name keeps the extension in its title,
  ;; so that a link says what kind of file it opens.
  (setq org-moor-title-with-extension t)

  ;; Moved from where things pile up -- taking a file there is tidying it,
  ;; and a copy left behind is the backlog this is for -- and copied from
  ;; anywhere else, where the file is in somebody's place for it.  Not a
  ;; desktop redirected into OneDrive: what is there is synced, and so
  ;; already somewhere other than this machine.  C-u C-u C-c m f turns the
  ;; choice round for one file.
  (setq org-moor-move-directories (list "~/Downloads/" "~/Desktop/")
        org-moor-directory-roots (list "~/Documents/")
        org-moor-files-function #'my/org-moor-files)

  ;; The list of replicas awaited and the prune list are tabulated lists,
  ;; which evil-collection puts in normal state, where RET is `evil-ret'
  ;; and d, u, x, t and o edit or move.  They sit in motion state, as
  ;; org-dock's list does, with their keys given back and listing again
  ;; on `gr'.
  (evil-set-initial-state 'org-moor-awaiting-mode 'motion)
  (evil-set-initial-state 'org-moor-prune-mode 'motion)
  (my/define-key
   (:map org-moor-awaiting-mode-map
         :state motion
         :key
         "RET" #'org-moor-awaiting-open
         "gr" #'revert-buffer)
   (:map org-moor-prune-mode-map
         :state motion
         :key
         "RET" #'org-moor-prune-visit
         "d" #'org-moor-prune-mark
         "u" #'org-moor-prune-unmark
         "x" #'org-moor-prune-execute
         "t" #'org-moor-prune-set-title
         "o" #'org-moor-prune-set-origin
         "gr" #'revert-buffer)))

(defun my/org-moor-files ()
  "Org files `org-moor-jump' looks in: the notes in memex, and the agenda.
The same tree `my/consult-org-headings-all' offers, so the two never
disagree about what exists: without `my/org-unlisted-directories'."
  (delete-dups
   (append (org-agenda-files t)
           (and org-directory (file-directory-p org-directory)
                (my/org-files-under
                 org-directory
                 (lambda (d)
                   (not (my/org-unlisted-file-p
                         (file-name-as-directory d)))))))))

;;;; The horizons above the project
;; org-foresight holds the two lowest altitudes -- projects and next actions --
;; and answers everything with the clock.  What is above them is a different
;; kind of question: not "does it fit" but "what is this in service of", which
;; no amount of time arithmetic reaches.  org-convect holds those rungs.
;;
;; Nothing here points downward.  A task carries a CATEGORY, CATEGORY is
;; inherited, and that is the whole of a task's relationship to the ladder --
;; so opening a five-minute job never costs a thought about purpose.  The climb
;; happens in the review and nowhere else.
(use-package org-convect
  :straight (org-convect :host github :repo "yoshzucker/org-convect"
                         :files ("*.el"))
  ;; The heaviest of the Org packages here, and the one asked for least
  ;; often -- a ladder is read when there is something to think through.  On
  ;; its own autoloads it costs the sessions that read one and no others.
  :defer t
  :init
  ;; Opening the space to think a project through, from either place it is
  ;; wanted: in the agenda the thought is "this needs breaking down", in the
  ;; file it is already being written.  The same letter in both, so there is
  ;; one thing to remember rather than two.
  ;;
  ;; `K' is one of the four letters org leaves unbound in the agenda (`K', `V',
  ;; `W', `Y') and the only one on the home row.  Every other key in this
  ;; config's agenda map had to displace something and say why; this one costs
  ;; nothing.  `k' beside it is `org-agenda-previous-line' -- a motion, not
  ;; something this could be mistaken for.
  ;;
  ;; The other two doors are `M-x': `org-convect-open' writes the frame and
  ;; `org-convect-add' writes a rung.  The frame, its guidance and the
  ;; `#+COLUMNS' line all come from the package and want no help below -- the
  ;; names are GTD's, kept in English so that anything written about the model
  ;; reads against the file directly, and the overlay adds its own two columns
  ;; when it loads.  The :GUIDE: drawers say what each rung is; they are
  ;; folded, nothing reads them back, and they are meant to be deleted once
  ;; they have done their job.
  (my/define-key
   (:map org-mode-map
         :after org
         :prefix "C-c"
         :key
         "k" #'org-convect-plan))
  (with-eval-after-load 'org-agenda
    (my/define-key
     (:map org-agenda-mode-map
           :key
           "K" #'org-convect-plan)))
  :config
  ;; org-convect reads its own list of files rather than the agenda's, so
  ;; the review and the area prompt reach the ladder there.
  (setq org-convect-files
        (list (expand-file-name "horizons.org" org-directory)))

  ;; The guidance is kept in both languages.  Reading it is the slow part of
  ;; writing a rung, and reading it in the language I think in is what makes
  ;; the difference between the four altitudes land.
  (setq org-convect-guide-language 'ja)

  ;; ACT's life domains: not a rung and not a hierarchy, but the check that
  ;; keeps the areas from turning out to be entirely about work.  Few is better
  ;; than many -- a domain nothing is ever written about becomes a blank that
  ;; gets skipped, and skipping is a habit.
  (setq org-convect-act-domains
        '("work" "family" "health" "learning" "friendship" "leisure"))
)

;;;; Tags on list items
;; An item takes tags at the end of its first line, as a heading does, so
;; whether an entry is a heading or an item no longer depends on whether
;; it needs one.  The mode makes C-c C-q, C-c - and C-c * carry them, and
;; export leave out an item tagged :noexport:.
(use-package org-item-tags
  :straight (org-item-tags :host github :repo "yoshzucker/org-item-tags")
  :after org
  :config
  (org-item-tags-mode 1))

;;;; Org rendered
;; An Org file drawn as a rendered document rather than as markup:
;; headings larger by level, as a rendered Markdown document has them, the
;; text a size up with air between the lines, wrapped at the edge of the
;; window, checkboxes, bullets and the markers of headings drawn as
;; symbols, todo keywords, priorities and tags as labels a size smaller
;; than their heading, and a heading's tags at the right edge.  What is typed stays
;; what it was -- `[ ]', `-', `*' -- and the cursor moves over it as
;; before; only what is drawn changes.  Still in the fixed-pitch font, so
;; a table and the columns Evil moves by line up.
;;
;; org-modern draws the symbols.  The sizes are this buffer's own, by face
;; remapping, so the agenda, other buffers and the theme keep theirs.

;; The text runs the width of the window, with no margin kept beside it:
;; a table as wide as the window is drawn whole, and widening the window
;; is what makes room for a wider one.  A paragraph, one long line, wraps
;; at the edge, between words or between Japanese characters.
;;
;; The mode is defined here, with org-modern, which draws most of it, and
;; in `:init', so that it is there for the first Org buffer; org-modern
;; loads when it is first turned on.
(use-package org-modern
  :defer t
  :init
  (defvar my/org-rendered-text-height 1.15
    "Height of the text in `my/org-rendered-mode', relative to the default.")

  (defvar my/org-rendered-heading-heights
    '((org-document-title . 1.8)
      (org-level-1 . 1.5)
      (org-level-2 . 1.3)
      (org-level-3 . 1.15)
      (org-level-4 . 1.05))
    "Heights of the headings in `my/org-rendered-mode', relative to the text.
Levels below the last one named are the size of the text.")

  (defvar-local my/org-rendered--remaps nil
    "The face remappings `my/org-rendered-mode' made in this buffer.")

  (defvar-local my/org-rendered--visual-line nil
    "Whether `visual-line-mode' was on before `my/org-rendered-mode' was.")

  (defun my/org-rendered-click (event)
    "Move to where EVENT clicked, and act on a checkbox or heading marker there.
A click on a checkbox ticks it; one on a heading's marker folds or
unfolds the heading.  Anywhere else it only moves point, as a click does."
    (interactive "e")
    (mouse-set-point event)
    (let ((pos (point)))
      (cond
       ((save-excursion
          (beginning-of-line)
          (and (looking-at org-list-full-item-re)
               (match-beginning 3)
               (<= (match-beginning 3) pos (match-end 3))))
        (org-toggle-checkbox))
       ((save-excursion
          (beginning-of-line)
          (and (looking-at org-outline-regexp)
               (< pos (match-end 0))))
        (org-cycle)))))

  ;; Org writes a heading's tags at `org-tags-column', counted in columns
  ;; of the text, and a heading drawn larger is wider for the same count:
  ;; the line runs past the edge and the tags wrap onto a line of their own.
  ;; Drawn here, the spaces before the tags reach to the right edge less
  ;; the tags' own width, as measured with this buffer's faces, so the tags
  ;; end at the edge whatever the size; the file keeps the spaces Org wrote,
  ;; or the one space a file not aligned by Org has.  A heading reaching
  ;; past where the tags start leaves the space no width, and the tags,
  ;; which no longer fit, wrap to the next line as a word does.  A heading
  ;; keeps room after its tags for the `...' a folded one ends in, so
  ;; folding does not push them onto a line of their own and they stand
  ;; in the same place folded or not.  The room is what ends a
  ;; first-level heading, the largest -- the space org-modern draws for
  ;; the last colon, and the `...' -- whatever the level, so every
  ;; heading's tags end on the same line down the page.
  (defun my/org-rendered--pixel-width (string)
    "Width in pixels of STRING as drawn with this buffer's faces.
`string-pixel-width' measures with the faces as they are everywhere,
not as this buffer remaps them, until Emacs 31."
    (let ((remaps face-remapping-alist))
      (with-current-buffer (get-buffer-create " *my/org-rendered-width*")
        (setq-local face-remapping-alist remaps)
        (erase-buffer)
        (insert string)
        (car (buffer-text-pixel-size nil nil t)))))

  (defun my/org-rendered--align-tags ()
    "Draw the spaces before the tags just matched so the tags end at the right edge.
Only on a heading or an item; for the keyword `my/org-rendered-mode' adds."
    (let ((pad (match-beginning 1))
          (beg (match-beginning 2))
          (last-colon (1- (match-end 2)))
          (end (match-end 0)))
      (pcase (save-excursion
               (goto-char beg)
               (cond ((org-at-heading-p) 'heading)
                     ((org-at-item-p) 'item)))
        ('nil nil)
        (kind
         (let ((tags (if (eq kind 'heading)
                         (concat (buffer-substring beg last-colon)
                                 (propertize " ..." 'face 'org-level-1))
                       (buffer-substring beg end))))
           (put-text-property
            pad beg 'display
            `(space :align-to
                    (- right (,(my/org-rendered--pixel-width tags)))))))))
    nil)

  (defvar-local my/org-rendered--keywords nil
    "The font-lock keywords `my/org-rendered-mode' added.")

  ;; A todo keyword, a priority and a tag are labels, of a few values
  ;; known beforehand, and a progress bar is drawn as one: a size smaller
  ;; than their heading, filled and weighted as the theme has them, and
  ;; italic.  Each is the theme's face with the slant added, by face
  ;; remapping.
  (defvar my/org-rendered-label-faces
    '((org-modern-todo :slant italic)
      (org-modern-done :slant italic)
      (org-modern-priority :slant italic)
      ;; Keywords of `org-modern-todo-faces'.
      (my/org-modern-ongo :slant italic)
      (my/org-modern-wait :slant italic)
      (org-modern-tag :slant italic)
      (org-modern-progress-complete :slant italic)
      (org-modern-progress-incomplete :slant italic))
    "Faces of the labels in `my/org-rendered-mode', and what is added to each.
Each is (FACE . ATTRIBUTES).")

  ;; org-modern gives a label its own face in place of the heading's, so
  ;; a label is a size smaller than the text, not than its heading.  The
  ;; heading's face is put back under whatever on the heading lacks it,
  ;; and a label is then a size smaller than its heading.  Not where it
  ;; has it already: a face's height is relative, and twice is larger.
  (defun my/org-rendered--heading-size ()
    "Put the heading's face under what lacks it on the heading just matched.
For the keyword `my/org-rendered-mode' adds."
    (let* ((level (org-reduced-level (- (match-end 1) (match-beginning 1))))
           (face (nth (% (1- level) org-n-level-faces) org-level-faces))
           (pos (match-end 1))
           (end (match-end 0)))
      (while (< pos end)
        (let ((next (next-single-property-change pos 'face nil end))
              (faces (ensure-list (get-text-property pos 'face))))
          (unless (memq face faces)
            (add-face-text-property pos next face t))
          (setq pos next))))
    nil)

  ;; A timestamp is a value to be read, not a label: drawn the size of
  ;; the line, in the colour the theme gives its text, italic, with no
  ;; fill.  An active one, a plan, is bold; an inactive one, a record, is
  ;; not, and the weight is all that tells them apart -- normal written
  ;; out, so that in a heading it is not the heading's bold.
  ;;
  ;; org-modern makes its face a label's, by inheriting it, and a
  ;; remapping added to a face cannot take an inherited size away, only
  ;; multiply it, so each is given here a definition of its own: the
  ;; text's foreground, without the label's size and fill.  The colour is
  ;; the theme's when the mode was turned on, and taken again when a
  ;; theme is enabled.
  (defvar my/org-rendered-date-faces
    '((org-modern-date-active :weight bold)
      (org-modern-time-active :weight bold)
      (org-modern-date-inactive :weight normal)
      (org-modern-time-inactive :weight normal))
    "Faces of timestamps, drawn in `my/org-rendered-mode' the size of the line.
Each is (FACE . ATTRIBUTES): FACE has the foreground of `default',
italic, and ATTRIBUTES added.")

  (defun my/org-rendered--date-faces ()
    "Give this buffer's `my/org-rendered-date-faces' the text's foreground.
Italic, with no background."
    (let ((foreground (face-foreground 'default nil t)))
      (pcase-dolist (`(,face . ,attributes) my/org-rendered-date-faces)
        (when (facep face)
          (face-remap-set-base
           face `(,@(and foreground `(:foreground ,foreground))
                  :slant italic ,@attributes))))))

  (defun my/org-rendered--date-faces-everywhere (&rest _)
    "Take the theme's text colour for timestamps again in every rendered buffer."
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when (bound-and-true-p my/org-rendered-mode)
          (my/org-rendered--date-faces)))))

  (defvar-keymap my/org-rendered-mode-map
    "<mouse-1>" #'my/org-rendered-click)

  (define-minor-mode my/org-rendered-mode
    "Draw this Org buffer as a rendered document, the markup left as typed.
Headings larger by level, the text larger with more space between the
lines and wrapped at the edge of the window by `visual-line-mode', the
markup drawn as symbols by `org-modern-mode', todo keywords, priorities
and tags as labels a size smaller than their heading, and the tags of a
heading or an item ending at the right edge.  A click on a checkbox ticks it,
and one on a heading's marker folds it.  Off, the markup is drawn plain."
    :keymap my/org-rendered-mode-map
    (mapc #'face-remap-remove-relative my/org-rendered--remaps)
    (setq my/org-rendered--remaps nil)
    (if my/org-rendered-mode
        (progn
          (push (face-remap-add-relative 'default :height my/org-rendered-text-height)
                my/org-rendered--remaps)
          ;; No border on org-modern's labels.  It draws one in the colour
          ;; of the surface, which stays behind as a frame on the line
          ;; `hl-line' marks.  Here rather than on the face, since
          ;; org-modern sets the border again each time it is turned on.
          ;; And the font's own width: PlemolJP has no condensed face, and
          ;; asked for one bold, Emacs finds no bold and draws it regular.
          (push (face-remap-add-relative 'org-modern-label :box nil :width 'normal)
                my/org-rendered--remaps)
          (pcase-dolist (`(,face . ,height) my/org-rendered-heading-heights)
            (push (face-remap-add-relative face :height height)
                  my/org-rendered--remaps))
          (setq-local line-spacing 0.2)
          (setq my/org-rendered--visual-line visual-line-mode)
          ;; Japanese has no spaces between words, so wrapping at spaces
          ;; alone breaks an item after its bullet, the one space it has,
          ;; and leaves the bullet on a line of its own.  By category it
          ;; may break between any two such characters too, keeping to
          ;; kinsoku: no `。' or `、' at the start of a line.
          (setq-local word-wrap-by-category t)
          (visual-line-mode 1)
          (org-modern-mode 1)
          ;; Once org-modern, loaded by its mode, has defined its faces.
          (my/org-rendered--date-faces)
          (pcase-dolist (`(,face . ,attributes) my/org-rendered-label-faces)
            (when (facep face)
              (push (apply #'face-remap-add-relative face attributes)
                    my/org-rendered--remaps)))
          ;; After org-modern's, so a label has its face to put the
          ;; heading's under, and the tags are measured as they are drawn.
          (setq my/org-rendered--keywords
                `(("^\\(\\*+\\)\\(?: .*\\)?$"
                   (0 (my/org-rendered--heading-size)))
                  (,(concat "\\([ \t]+\\)\\(:\\(?:" org-tag-re ":\\)+\\)[ \t]*$")
                   (0 (my/org-rendered--align-tags)))))
          (font-lock-add-keywords nil my/org-rendered--keywords 'append)
          (font-lock-flush))
      (font-lock-remove-keywords nil my/org-rendered--keywords)
      (setq my/org-rendered--keywords nil)
      (mapc #'face-remap-reset-base (mapcar #'car my/org-rendered-date-faces))
      (kill-local-variable 'line-spacing)
      (kill-local-variable 'word-wrap-by-category)
      (unless my/org-rendered--visual-line
        (visual-line-mode -1))
      (org-modern-mode -1)))

  ;; On in every Org buffer, and `C-c v', for view, to switch between the
  ;; rendered document and the markup plain.
  (add-hook 'org-mode-hook #'my/org-rendered-mode)
  (add-hook 'enable-theme-functions #'my/org-rendered--date-faces-everywhere)
  (my/define-key
   (:map org-mode-map
         :after org
         :key "C-c v" #'my/org-rendered-mode))
  :config
  ;; Each keyword in the colour Org gives it, as `org-todo-keyword-faces'
  ;; has it; org-modern does not read that, and draws every open keyword
  ;; in `org-todo''s.
  (setq org-modern-todo-faces
        '(("ONGO" . my/org-modern-ongo)
          ("WAIT" . my/org-modern-wait)))

  ;; Every symbol one column wide in PlemolJP NF, as the characters it
  ;; replaces are, so lines do not move when a box is ticked.  ○ and ◉,
  ;; the obvious pair, are two columns and one here, drawn at two sizes.
  ;; The circles are the Nerd Font's radioboxes (md-radiobox_blank,
  ;; md-radiobox_marked, md-circle_half_full), each with its space, since
  ;; these icons are drawn wider than they advance.
  (setq org-modern-checkbox
        '((?X . "\U000F043E ") (?- . "\U000F1396 ") (?\s . "\U000F043D ")))

  ;; A table's vertical lines as thin as its horizontal ones, which are an
  ;; underline; at the default of three pixels the columns read as walls.
  (setq org-modern-table-vertical 1)

  ;; The defaults put `-' as an en dash, two columns here.
  (setq org-modern-list '((?- . "•") (?+ . "◦") (?* . "•")))

  ;; A heading's marker says whether it is folded, as the chevron beside a
  ;; heading of most outliners does (md-chevron_right, md-chevron_down).
  ;; One pair for every level: the size already tells the levels apart.
  (setq org-modern-star 'fold
        org-modern-fold-stars '(("\U000F0142" . "\U000F0140"))))

;;;; memex's history
;; memex is written to by hand and by agents -- Claude Code, and others that
;; reach the files by other ways -- and is rewritten as much as added to, so
;; Git keeps what was there before.  Everything changed is committed once an
;; hour, by whoever wrote it; an hour is the most that can be overwritten
;; before it is kept.
;;
;; From Emacs rather than launchd: memex is under ~/Documents, which macOS
;; lets Emacs into and refuses a job launchd starts, unless sh or git is
;; given access to every file.  A git Emacs starts is let in with it.  So
;; nothing is committed while Emacs is not running; what changed meanwhile
;; goes in the next commit.
;;
;; Only where it is turned on, in the repository's own configuration:
;;
;;   git -C ~/Documents/memex config memex.autocommit true
;;
;; That configuration is in the history, kept outside iCloud, so it holds
;; for this machine's history of memex and no other: not for a machine that
;; syncs the same memex, nor for a memex elsewhere, nor for one made again.
;; Turned on in a repository with no commit, the next commit is its first.
(defvar my/memex-commit-interval 3600
  "Seconds between the commits of memex's changes.")

(defvar my/memex-commit-timer nil
  "The timer that commits memex's changes.")

(defun my/memex--git (dir args then &optional otherwise)
  "Run git with ARGS in DIR; call THEN with its output if it succeeds.
If it fails, call OTHERWISE with its output, or without OTHERWISE say
the failure in the echo area, with what git said."
  (let ((default-directory dir)
        (buffer (generate-new-buffer " *memex-git*")))
    (make-process
     :name "memex-git"
     :buffer buffer
     :command (cons "git" args)
     :connection-type 'pipe
     :noquery t
     :sentinel
     (lambda (process _event)
       (unless (process-live-p process)
         (let ((output (with-current-buffer buffer (buffer-string))))
           (kill-buffer buffer)
           (cond ((zerop (process-exit-status process))
                  (funcall then output))
                 (otherwise (funcall otherwise output))
                 (t (message "memex: git %s failed: %s"
                             (car args) (string-trim output))))))))))

(defun my/memex-commit-message (files)
  "The message for a commit of FILES, the paths changed."
  (let ((shown (seq-take files 3))
        (more (- (length files) 3)))
    (concat "Update " (string-join shown ", ")
            (when (> more 0) (format " and %d more" more)))))

(defun my/memex-commit (&optional dir then)
  "Commit every change in memex, or in DIR; then call THEN, if given.
Only where DIR is a repository with `memex.autocommit' turned on in its
own configuration; elsewhere nothing is done."
  (interactive)
  (let ((dir (file-name-as-directory (expand-file-name (or dir org-directory))))
        (then (or then #'ignore)))
    (if (not (file-exists-p (expand-file-name ".git" dir)))
        (funcall then)
      (my/memex--git
       dir '("config" "--local" "--bool" "--get" "memex.autocommit")
       (lambda (value)
         (if (not (equal (string-trim value) "true"))
             (funcall then)
           (my/memex--git
            dir '("add" "--all")
            (lambda (_)
              (my/memex--git
               dir '("diff" "--cached" "--name-only" "-z")
               (lambda (output)
                 (let ((files (split-string output "\0" t)))
                   (if (null files)
                       (funcall then)
                     (my/memex--git
                      dir (list "commit" "--quiet" "--message"
                                (my/memex-commit-message files))
                      (lambda (_) (funcall then)))))))))))
       ;; Not set at all is git's failure, and is off.
       (lambda (_) (funcall then))))))

(unless noninteractive
  (when (timerp my/memex-commit-timer)
    (cancel-timer my/memex-commit-timer))
  (setq my/memex-commit-timer
        (run-at-time my/memex-commit-interval my/memex-commit-interval
                     #'my/memex-commit)))

(provide 'my-app-org)
;;; my-app-org.el ends here
