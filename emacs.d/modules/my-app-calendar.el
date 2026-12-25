;;; my-app-calendar.el --- Calendars, ingested into the day -*- lexical-binding: t; -*-

;;; Commentary:
;; Everything external that has a time on it, brought into one `calendar.org'
;; so it reaches org-agenda, org-foresight and org-dayflow -- none of which
;; need to know where an event came from.
;;
;; The machinery is org-calsync.  What is here is only what is true of me:
;; which feed this machine has, which of its calendars are worth importing,
;; and what the abstracted export is called.
;;
;; One feed per machine, and they are deliberately different.  On the company
;; Windows the source is Outlook over COM -- local, so no application
;; registration, no tenant consent and no token.  On this Mac it is
;; Calendar.app, which already carries the abstracted busy blocks the Windows
;; side mails over, so a single sync brings in private life and the shape of
;; the working week together.
;;
;; The two never meet: `org-directory' is iCloud here and OneDrive there, and
;; those do not sync to each other.  Meeting detail stays on the company
;; machine; the only thing that crosses is the busy ics, which carries a label
;; and a time and nothing else.

;;; Code:

;; Do NOT `require' org at top level.  Modules are loaded as *source* and
;; alphabetically, so this file is read before my-editor-evil; a top-level
;; require would pull org in ahead of evil and break the evil -> org ->
;; org-roam order that org-roam's `:config' depends on.

(use-package org-calsync
  :straight (org-calsync :host github :repo "yoshzucker/org-calsync"
                         :files ("*.el" ("script" "script/*")))
  ;; No key reaches this one: what wants it is the agenda, which cannot show
  ;; a meeting it has not been told about.  `:init' below is what fetches it,
  ;; on the agenda rather than on Org, so opening a plain Org file does not.
  :defer t
  :init
  ;; Keep the feature self-contained: rather than hard-coding calendar.org into
  ;; `my/org-agenda-files-refresh', advise it, so deleting this file takes the
  ;; calendar out of the agenda on its own.
  ;;
  ;; In `:init' rather than `:config' because the agenda can be asked for
  ;; before anything has loaded the package, and an agenda built without
  ;; this advice is an agenda with no meetings in it -- silently, which is
  ;; the worst way for a calendar to be missing.
  ;;
  ;; It asks whether the package is here rather than fetching it: the refresh
  ;; runs from `emacs-startup-hook', and a `require' in this body would drag
  ;; Org in there, which is the one place the whole of this arrangement is
  ;; trying not to be.
  (defun my/org-calendar--add-to-agenda-files (&rest _)
    "Append the calendar file to `org-agenda-files' when it exists.
Does nothing until org-calsync is loaded: the name of the file is the
package's to say, and `org-agenda' below is where it is asked for."
    (when (featurep 'org-calsync)
      (let ((cal (org-calsync-file)))
        (when (and cal (file-exists-p cal))
          (add-to-list 'org-agenda-files cal)))))

  (advice-add 'my/org-agenda-files-refresh :after
              #'my/org-calendar--add-to-agenda-files)

  ;; The agenda is the one thing that has to have the calendar in the list
  ;; already, so it is the trigger as well -- whichever comes first, this
  ;; or, on Windows, the sync timer below.  Asking again is what puts the
  ;; file in a list that was built before there was a package to name it.
  (with-eval-after-load 'org-agenda
    (require 'org-calsync)
    (my/org-agenda-files-refresh))

  ;; A first sync creates calendar.org where there was none, and the agenda
  ;; list here is built by hand rather than from a directory, so it has to be
  ;; asked again once the file exists.
  (add-hook 'org-calsync-after-sync-hook #'my/org-agenda-files-refresh)

  ;; On Windows the meetings are synced while I am away from the keyboard:
  ;; after five minutes with no input, if the last sync is two hours old.  A
  ;; sync holds Emacs for the ten seconds or so Outlook takes, which is why
  ;; it waits for an idle spell, and never comes while the minibuffer is in
  ;; use.  Nor while calendar.org has changes not yet saved, which
  ;; org-calsync will not sync over: waiting for the save is quieter than
  ;; a failure on every idle spell.  A sync that fails says so in one line
  ;; and is tried again on the next idle spell.  Any sync counts as
  ;; the last one, `M-x org-calsync' as well.
  ;;
  ;; Org arrives with the first sync rather than before: the timer asks for
  ;; org-calsync only once a sync is due.
  (when (eq system-type 'windows-nt)
    (defvar my/org-calendar--last-sync nil
      "When a sync last finished, as a time; nil before the first.")

    (defun my/org-calendar--note-sync ()
      "Record now as the time of the last sync."
      (setq my/org-calendar--last-sync (current-time)))
    (add-hook 'org-calsync-after-sync-hook #'my/org-calendar--note-sync)

    (defun my/org-calendar--sync-when-idle ()
      "Sync the work calendar when the last sync is two hours old.
Not while the minibuffer is in use, nor while calendar.org has unsaved
changes.  A failure is a message, not an error."
      (when (and (zerop (minibuffer-depth))
                 (or (null my/org-calendar--last-sync)
                     (>= (float-time (time-since my/org-calendar--last-sync))
                         (* 2 60 60))))
        (condition-case err
            (progn
              (require 'org-calsync)
              (let ((buffer (find-buffer-visiting (org-calsync-file))))
                (unless (and buffer (buffer-modified-p buffer))
                  (org-calsync 'work))))
          (error
           (message "org-calsync: sync failed: %s"
                    (error-message-string err))))))

    (defvar my/org-calendar--idle-timer nil
      "The idle timer that runs `my/org-calendar--sync-when-idle'.")
    (when (timerp my/org-calendar--idle-timer)
      (cancel-timer my/org-calendar--idle-timer))
    (setq my/org-calendar--idle-timer
          (run-with-idle-timer (* 5 60) t #'my/org-calendar--sync-when-idle)))
  :config
  ;; Loaded by a sync from the timer with no agenda yet: the list was built
  ;; before this package could name its file, so it is asked once more now
  ;; that it can.
  (my/org-agenda-files-refresh)

  ;; What is over is cleared out on every sync, in two steps.  A meeting
  ;; nobody wrote under -- no note, no clock, no sub-heading -- goes the day
  ;; after it ended: meetings multiply, and one that left nothing behind has
  ;; nothing to come back to.  One that did stays until the longest look
  ;; back is done with it, and is then archived with everything under it --
  ;; unless a TODO in it is still open, which keeps it in the agenda.
  ;; That look back is the weekly review's baseline,
  ;; `org-foresight-review-window', which also covers the past week of
  ;; `C-c a c'; the two numbers move together.
  (setq org-calsync-delete-after-days 0
        org-calsync-archive-after-days 35)

  (defun my/org-calendar--archive-after-sync ()
    "Archive what is long over, and say so when anything moved.
An archive with unsaved changes is left alone for this sync, in a message
rather than an error, so the sync itself still counts as done."
    (condition-case err
        (let ((n (org-calsync-archive)))
          (when (> n 0)
            (message "org-calsync: %d archived" n)))
      (user-error
       (message "org-calsync: not archived: %s" (error-message-string err)))))
  (add-hook 'org-calsync-after-sync-hook #'my/org-calendar--archive-after-sync)

  (pcase system-type
    ('windows-nt
     (require 'org-calsync-outlook)
     ;; A category says what a thing is, so it is `meeting' and not the name
     ;; of the product the calendar happens to live in.
     (setq org-calsync-sources
           '((work :fetch org-calsync-outlook-fetch :category "meeting"))
           org-calsync-outlook-days 30)

     ;; The bridge out.  Japanese, because it is read on my phone.
     (require 'org-calsync-busy)
     (setq org-calsync-busy-label "予定あり"
           org-calsync-busy-days 60
           org-calsync-busy-compose-function #'org-calsync-outlook-compose))

    ('darwin
     (require 'org-calsync-macos)
     (setq org-calsync-sources
           '((private :fetch org-calsync-macos-fetch)))

     ;; Named one at a time, and each with what it is.  Taking the store
     ;; wholesale would bring in the weather feed, the holidays, the birthdays
     ;; and Siri's guesses, and an agenda that shows tomorrow's forecast beside
     ;; tomorrow's meetings is one that stops being read.
     ;;
     ;; `Work' is the working week arriving the long way round: exported from
     ;; the company machine as busy.ics -- times and the word 予定あり, nothing
     ;; else -- mailed out, and subscribed to here.  It is `work' and not
     ;; `meeting' because that is all that survives the crossing: an hour that
     ;; is taken, at work.  Calling it a meeting would be a claim about
     ;; something the file deliberately does not contain, and one this machine
     ;; would then act on -- the board would ask for preparation for a block
     ;; with no subject, which can only be prepared for where the subject is.
     ;;
     ;; The name is the only thing that crosses, so it carries the meaning: an
     ;; ics `CATEGORIES:' line does not survive Calendar.app, whose event
     ;; objects have no such field for the reader to ask for.
     (setq org-calsync-macos-calendars
           '(("Personal" . "personal")
             ("Family"   . "family")
             ("Event"    . "event")
             ("Work"     . "work"))
           org-calsync-macos-days 60))))

(provide 'my-app-calendar)
;;; my-app-calendar.el ends here
