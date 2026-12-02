;;; touring.el --- Tour buffers, follows and demos  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Kyle Andrews

;; Author: Kyle Andrews <kyle.c.andrews@gmail.com>
;; Maintainer: Kyle Andrews <kyle.c.andrews@gmail.com>
;; Version: 0.1.0
;; Keywords: convenience
;; Package-Requires: ((emacs "27.1"))

;; This file is NOT part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; A tour is a plist (:name NAME :stops STOPS [:on-error POLICY]) held in
;; `tr--tours' under NAME.  A stop is a plist
;;
;;     (:label LABEL :form FORM [:on-error POLICY] [:preview FUNCTION])
;;
;; where FORM is data that is `eval'ed when the stop runs.  Because FORM is
;; ordinary data, tours print, read and edit as plain sexps.
;;
;; Stop bodies are evaluated in a null lexical environment, so they can see
;; special variables (defvar, defcustom) but not `let' bindings.
;;
;; Tours nest: when a stop's form evaluates to a tour plist the tour is
;; entered at its first stop.  `tr-plan-tour' plans a bare nested
;; `tr-plan-tour' action eagerly and stores the resulting plist as data, so
;; `tr-raise-tour' can recognise and inline it.
;;
;; Navigation is linear across the whole tree: forward past a sub-tour's last
;; stop resumes the parent after the stop that spawned it, and backward out of
;; a sub-tour lands on the parent stop *before* the spawner, rewound into the
;; deepest last stop there.  Previous stops re-run their bodies.

;;; Code:

(require 'pp)

;;;; State

(defgroup tr nil
  "Tour buffers, follows and demos."
  :group 'convenience
  :prefix "tr-")

(defvar tr--tours (make-hash-table :test #'equal)
  "Registry of tours, keyed by name.")

(defvar tr--stack nil
  "Stack of (TOUR-NAME . INDEX) frames, innermost first.  INDEX is 0-based.")

(defvar tr--origin nil
  "The (BUFFER POINT) pair to return to when the tour ends.")

(defvar tr--current-tour nil
  "Name of the tour whose stops are being taken.")

(defvar tr--max-back-depth 32
  "Guard against a sub-tour chain that loops back on itself.")

(defconst tr--plan-tour-head 'tr-plan-tour
  "Head symbol of a nested tour-planning form, for `tr--eager-p'.")

(defcustom tr-error-policy 'ask
  "What to do when a stop signals an error.
One of `ask', `skip', `retry' or `abort'.  A stop's own `:on-error' wins,
then its tour's `:on-error', then this."
  :type '(choice (const :tag "Ask" ask)
                 (const :tag "Skip the stop" skip)
                 (const :tag "Retry the stop" retry)
                 (const :tag "Abort the tour" abort)))

(defcustom tr-tour-directory (expand-file-name "touring/" user-emacs-directory)
  "Where `tr-save-tour' writes tour files."
  :type 'directory)

(defcustom tr-tour-menu nil
  "Hierarchical menu used by `tr-pick-tour'.
Each entry is a tour name (string) or (LABEL . CHILDREN).  When nil all
registered tours are offered flat."
  :type '(repeat (choice (string :tag "Tour")
                         (cons :tag "Group" string (repeat sexp)))))

(defcustom tr-menu-show-unlisted t
  "When non-nil, add an \"Other tours\" group for tours missing from `tr-tour-menu'."
  :type 'boolean)

(defcustom tr-preview-open-files nil
  "When non-nil, visit unopened files to produce stop previews.
Previews never run a stop's body; this only controls whether an unvisited
file may be read in order to show its contents."
  :type 'boolean)

;;;; Debugging

(defvar tr-debug-log "/tmp/tr-preview.log"
  "Where the preview instrumentation appends window state.")

(defun tr-debug-log-state (label)
  "Append one line describing the window state to `tr-debug-log'.
Written with `write-region' rather than into a buffer, so it survives
`C-g', a wedged minibuffer, and killing Emacs."
  (write-region
   (format "%s sel=%S mini=%S mb-sel=%S active=%S pt=%S\n  %S\n"
           label
           (selected-window)
           (window-minibuffer-p (selected-window))
           (minibuffer-selected-window)
           (active-minibuffer-window)
           (point)
           (mapcar (lambda (w) (list (window-buffer w) (window-point w)))
                   (window-list nil 'nomini)))
   nil tr-debug-log t 'silent))

;;;###autoload
(defun tr-debug-instrument ()
  "Log window state around every preview step, then clear the log.
Evaluate this BEFORE opening the stop menu."
  (interactive)
  (when (file-exists-p tr-debug-log) (delete-file tr-debug-log))
  (advice-add 'tr--preview-update :before
              (lambda (&rest _) (tr-debug-log-state "update")))
  (advice-add 'tr--preview-show :before
              (lambda (&rest _) (tr-debug-log-state "show-before")))
  (advice-add 'tr--preview-show :after
              (lambda (&rest _) (tr-debug-log-state "show-after")))
  (advice-add 'tr--preview-eval :before
              (lambda (&rest _) (tr-debug-log-state "eval-before")))
  (advice-add 'tr--preview-eval :after
              (lambda (&rest _) (tr-debug-log-state "eval-after")))
  (advice-add 'tr--preview-teardown :before
              (lambda (&rest _) (tr-debug-log-state "teardown")))
  (message "Logging preview window state to %s" tr-debug-log))

;;;###autoload
(defun tr-debug-uninstrument ()
  "Remove the preview logging advice added by `tr-debug-instrument'."
  (interactive)
  (dolist (fn '(tr--preview-update tr--preview-show tr--preview-eval
                tr--preview-teardown))
    (advice-mapc (lambda (f _props) (advice-remove fn f)) fn))
  (message "Preview logging removed"))

;;;; Data

(defun tr--tour-p (x)
  "Non-nil if X looks like a tour plist."
  (and (consp x) (plist-member x :stops)))

(defun tr--stops (name)
  "Return the stop list of the tour named NAME."
  (plist-get (gethash name tr--tours) :stops))

(defun tr--register-tour (tour)
  "Register TOUR in `tr--tours' under its :name, replacing any namesake."
  (puthash (plist-get tour :name) tour tr--tours)
  tour)

(defun tr--read-tour-name (&optional prompt)
  "Read the name of a registered tour, prompting with PROMPT."
  (let (names)
    (maphash (lambda (k _) (push k names)) tr--tours)
    (when (null names) (user-error "No tours defined"))
    (completing-read (or prompt "Tour: ") (sort names #'string<) nil t)))

(defun tr--form-preview (form)
  "Return a short one-line rendering of FORM."
  (let ((s (prin1-to-string form)))
    (if (> (length s) 48) (concat (substring s 0 45) "...") s)))

(defun tr--list-delete (lst index)
  "Return a copy of LST without its INDEXth element."
  (let ((idx 0) out)
    (dolist (x lst (nreverse out))
      (unless (= idx index) (push x out))
      (setq idx (1+ idx)))))

(defun tr--list-move (lst from to)
  "Return a copy of LST with element FROM moved to index TO."
  (let ((item (nth from lst))
        (rest (tr--list-delete lst from))
        (idx 0)
        out)
    (if (>= to (length rest))
        (append rest (list item))
      (dolist (x rest (nreverse out))
        (when (= idx to) (push item out))
        (push x out)
        (setq idx (1+ idx))))))

(defun tr--insert-at (lst index item)
  "Return LST with ITEM inserted at INDEX."
  (if (or (<= index 0) (null lst))
      (cons item lst)
    (cons (car lst) (tr--insert-at (cdr lst) (1- index) item))))

(defun tr--tour-file (name)
  "Return the file `tr-save-tour' uses for the tour named NAME."
  (expand-file-name
   (concat (replace-regexp-in-string "[^[:alnum:]-]" "_" name) ".eld")
   tr-tour-directory))

;;;; The frame stack

(defun tr--up-one ()
  "Pop the innermost frame.  Return non-nil if a parent tour remains."
  (pop tr--stack)
  (when tr--stack (setq tr--current-tour (caar tr--stack)))
  tr--stack)

(defun tr-end-tour ()
  "End the current tour and return to where it began."
  (interactive)
  (let ((origin tr--origin))
    (cond
     ((null origin) nil)
     ((buffer-live-p (car origin))
      (switch-to-buffer (car origin))
      (goto-char (cadr origin)))
     (t (message "Origin buffer is gone; staying put")))
    (setq tr--stack nil
          tr--current-tour nil
          tr--origin nil)))

(defun tr--descend (name &optional index)
  "Push a frame for tour NAME at INDEX (default 0).  Runs nothing."
  (unless (tr--stops name) (user-error "No such tour: %s" name))
  (push (cons name (or index 0)) tr--stack)
  (setq tr--current-tour name))

;;;; Running stops

(defun tr--error-policy (stop)
  "Return the policy to apply when STOP fails.
The stop's `:on-error', then its tour's, then `tr-error-policy'."
  (or (plist-get stop :on-error)
      (let ((tour (and tr--stack (gethash (caar tr--stack) tr--tours))))
        (and tour (plist-get tour :on-error)))
      tr-error-policy))

(defun tr--error-choice (stop err)
  "Return `skip', `retry' or `abort' for ERR raised by STOP."
  (let ((policy (tr--error-policy stop)))
    (if (eq policy 'ask)
        (pcase (car (read-multiple-choice
                     (format "Stop %S failed: %s"
                             (plist-get stop :label)
                             (error-message-string err))
                     '((?s "skip") (?r "retry") (?a "abort"))))
          (?s 'skip) (?r 'retry) (?a 'abort) (_ 'skip))
      policy)))

(defun tr--run-stop (stop)
  "Evaluate STOP's form and return its value, honouring the error policy."
  (let (value done)
    (while (not done)
      (condition-case err
          (setq value (eval (plist-get stop :form) t)
                done t)
        (error
         (pcase (tr--error-choice stop err)
           ('retry nil)
           ('abort (signal (car err) (cdr err)))
           (_ (setq done t))))))
    value))

(defun tr--run-current-stop ()
  "Run the innermost frame's stop, descending into any tour it yields.
Walks out of finished sub-tours until one of them yields a value, or the
whole tree is done, in which case the tour is ended.  Returns that value."
  (catch 'tr-done
    (while tr--stack
      (let* ((frame (car tr--stack))
             (stops (tr--stops (car frame))))
        (if (>= (cdr frame) (length stops))
            (if (tr--up-one)
                (setcdr (car tr--stack) (1+ (cdar tr--stack)))
              (tr-end-tour)
              (throw 'tr-done nil))
          (let ((value (tr--run-stop (nth (cdr frame) stops))))
            (if (tr--tour-p value)
                (tr--descend (plist-get value :name) 0)
              (throw 'tr-done value))))))))

(defun tr--run-at (index)
  "Position the innermost frame at INDEX and run that stop."
  (unless tr--stack (user-error "No tour in progress"))
  (setcdr (car tr--stack) index)
  (tr--run-current-stop))

(defun tr--rewind-deep (depth)
  "Rewind tours entered below stack DEPTH to their deepest last stop.
DEPTH is the stack height recorded before the run that may have descended,
so stops of the frame that was positioned by that run are never re-run.
Does nothing when the run entered no sub-tour."
  (let ((guard 0)
        (more t))
    (while (and more tr--stack
                (> (length tr--stack) depth)
                (< guard tr--max-back-depth))
      (setq guard (1+ guard))
      (let* ((frame (car tr--stack))
             (last (1- (length (tr--stops (car frame))))))
        (if (or (< last 0) (<= last (cdr frame)))
            (setq more nil)
          (let ((frames (length tr--stack)))
            (tr--run-at last)
            (setq more (> (length tr--stack) frames))))))))

(defun tr-next-stop ()
  "Move to the next stop, announcing the end of the tour when there is none."
  (interactive)
  (unless tr--stack (user-error "No tour in progress"))
  (let ((name (caar (last tr--stack))))
    (tr--run-at (1+ (cdr (car tr--stack))))
    (unless tr--stack
      (message "Tour %s finished" name))))

(defun tr-prev-stop ()
  "Move to the previous stop, walking backwards through the whole tree.
Re-runs the previous stop's body; a sub-tour entered by that run is left on
its deepest last stop rather than its first."
  (interactive)
  (unless tr--stack (user-error "No tour in progress"))
  (let ((frame (car tr--stack)))
    (cond
     ((> (cdr frame) 0)
      (let ((depth (length tr--stack)))
        (tr--run-at (1- (cdr frame)))
        (tr--rewind-deep depth)))
     ((or (null (cdr tr--stack))
          (<= (cdr (cadr tr--stack)) 0))
      (message "Already at the first stop"))
     (t
      (tr--up-one)
      (let ((depth (length tr--stack)))
        (tr--run-at (1- (cdr (car tr--stack))))
        (tr--rewind-deep depth))))))

;;;; Previews

(defvar tr--preview-window nil
  "Window last used for a stop preview.")

(defvar tr--preview-restore nil
  "Alist of (WINDOW . BUFFER) to put back once previews are done.")

(defvar tr--preview-table nil
  "Alist mapping completion candidates to stops, for previews.")

(defun tr--preview-windows ()
  "Return the ordinary windows of the selected frame, minibuffer excluded."
  (window-list (selected-frame) 'nomini))

(defun tr--preview-window-get ()
  "Return the window to preview in, borrowing one if need be.
Never returns the selected window, since `set-window-buffer' on it would
change `current-buffer' under the caller.  Outside the minibuffer the sole
ordinary window *is* selected, so this returns nil there and the caller
shows no preview; inside the minibuffer the selected window is the
minibuffer's, so the ordinary window is borrowed as intended."
  (or (and tr--preview-window (window-live-p tr--preview-window)
           tr--preview-window)
      (setq tr--preview-window
            (car (delq (selected-window) (tr--preview-windows))))))

(defun tr--preview-show (target)
  "Display TARGET, a (BUFFER . POSITION) cons or a string, reusing a window.
Does nothing when no window may be borrowed.  Never selects a window, and
restores whatever was selected on the way out.

That last part is not tidiness.  This runs from `post-command-hook' while the
minibuffer is active, so the selected window is the minibuffer window and the
candidates live in it.  Rearranging windows from there -- `set-window-buffer',
`set-window-point', or anything a follow left behind -- can leave the
minibuffer unselected, which strands point in the preview and makes the
completion menu respond oddly or not at all."
  (when target
    (let ((win (tr--preview-window-get)))
      (when win
        (save-selected-window
          (let* ((string-target (not (consp target)))
                 (buf (if string-target
                          (get-buffer-create " *tr-preview*")
                        (car target))))
            (when (buffer-live-p buf)
              (when string-target
                (with-current-buffer buf
                  (unless (derived-mode-p 'special-mode) (special-mode))
                  (let ((inhibit-read-only t))
                    (erase-buffer)
                    (insert target))))
              (unless (eq (window-buffer win) buf)
                (unless (assq win tr--preview-restore)
                  (push (cons win (window-buffer win)) tr--preview-restore))
                (set-window-buffer win buf))
              (set-window-point
               win
               (min (if string-target
                        (with-current-buffer buf (point-min))
                      (cdr target))
                    (with-current-buffer buf (point-max)))))))))))

(defvar tr--preview-created nil
  "Buffers created by stop previews during the current stop menu.
A `:preview t' stop runs its body for real, so it can visit a file, open a
man page or move an Info node.  Whatever it left behind that was not there
before is recorded here, so `tr--preview-teardown' can remove it when the
menu is finished instead of leaving a pile of buffers behind.")

(defun tr--preview-teardown ()
  "Put borrowed windows back and remove the buffers previews created.
A preview that visited a file or opened a man page leaves a buffer behind;
once the menu is finished, those are killed, so browsing a long menu does not
accumulate them.  Buffers the user already had are never touched, and a
buffer that is modified or holds a running process is spared, since killing
it would prompt and a preview must never do that.

Killing the buffer a preview was showing also puts that window back to
whatever it displayed before, because `replace-buffer-in-windows' switches it
to the previous buffer in the window's history -- so on an aborted menu the
navigation usually undoes itself along with the buffer."
  (dolist (cell tr--preview-restore)
    (when (window-live-p (car cell))
      (set-window-buffer (car cell) (cdr cell))))
  (let ((kill-buffer-query-functions nil))
    (dolist (buf tr--preview-created)
      (when (and (buffer-live-p buf)
                 (not (buffer-modified-p buf))
                 (not (get-buffer-process buf)))
        (kill-buffer buf))))
  (setq tr--preview-restore nil
        tr--preview-created nil
        tr--preview-window nil))

(defun tr--preview-spec-target (spec)
  "Return (BUFFER . POSITION) for buffer SPEC, or a string saying why not."
  (let* ((what (if (consp spec) (car spec) spec))
         (pos (and (consp spec) (cdr spec)))
         (buf (cond ((bufferp what) what)
                    ((get-buffer what))
                    ((and tr-preview-open-files
                          (stringp what)
                          (file-readable-p what))
                     (find-file-noselect what)))))
    (if buf
        (cons buf (or pos 1))
      (format "%s -- not visited yet" what))))

(defun tr--preview-pick-window (snapshot)
  "Return the window a preview should show, given SNAPSHOT.
SNAPSHOT is an alist of (WINDOW . BUFFER) taken before the body ran.  A
window counts when it is new or now shows a different buffer.  The window
selected before the minibuffer opened wins; failing that a lone changed
window is taken, which is how `describe-symbol' and `man' put their page on
screen.  Several changed windows are ambiguous and yield nil."
  (let ((changed nil)
        (selected (minibuffer-selected-window)))
    (dolist (cell snapshot)
      (let ((win (car cell)))
        (when (and (window-live-p win)
                   (not (eq (window-buffer win) (cdr cell))))
          (push win changed))))
    (dolist (win (window-list nil 'nomini))
      (unless (assq win snapshot)
        (push win changed)))
    (cond ((null changed) nil)
          ((memq selected changed) selected)
          ((null (cdr changed)) (car changed))
          (t nil))))

(defun tr--preview-pick-buffer (snapshot)
  "Return the buffer a preview should show, given SNAPSHOT.
SNAPSHOT is an alist of (BUFFER . TICK) taken before the body ran.  A buffer
counts when it is new or its text changed, which is what catches a follow
that refills an existing *Help* buffer rather than creating one.  Among the
candidates a buffer that is on screen wins, so an incidental write to
*Messages* cannot compete with the page the follow just produced.  Nil when
nothing changed, or when the choice would be a guess."
  (let ((changed nil)
        (shown nil))
    (dolist (cell snapshot)
      (let ((buf (car cell)))
        (when (and (buffer-live-p buf)
                   (/= (buffer-chars-modified-tick buf) (cdr cell)))
          (push buf changed)
          (when (get-buffer-window buf t) (push buf shown)))))
    (dolist (buf (buffer-list))
      (unless (assq buf snapshot)
        (push buf changed)
        (when (get-buffer-window buf t) (push buf shown))))
    (cond ((null changed) nil)
          ((and shown (null (cdr shown))) (car shown))
          ((null (cdr changed)) (car changed))
          (t nil))))

(defvar tr--preview-evaluating nil
  "Non-nil while a stop body is being evaluated for a preview.
Guards against a follow that itself opens a minibuffer, which would
otherwise re-enter the preview machinery while the first preview is still
running.")

(defun tr--preview-eval (stop)
  "Run STOP's body quietly and return a preview of where it landed, or nil.
Errors are swallowed: a preview must never prompt, signal or leave the
minibuffer, so this bypasses `tr--run-stop' and its `:on-error' policy.
Only stops whose author declared them safe with `:preview' of t reach here.

The body runs with `display-buffer' intercepted, so nothing on screen moves.
That is not caution but the whole point: a follow that displays a buffer while
a minibuffer is active has its display undone by the minibuffer's own window
bookkeeping on the next command, and steals the selection on the way, which is
what made live previews flash and then strand the menu.  Interception also
answers the question the tick comparison was only guessing at, because the
buffer the follow asked to display is the buffer to preview.

Returns (BUFFER . POSITION) when the body handed back a live buffer or a
marker, when it asked to display one, when a window changed anyway, or when
exactly one buffer was created or refilled; nil when nothing observable
happened, so the caller falls back to showing the form."
  (unless tr--preview-evaluating
    (let* ((buffers (mapcar (lambda (buf)
                              (cons buf (buffer-chars-modified-tick buf)))
                            (buffer-list)))
           (windows (mapcar (lambda (win) (cons win (window-buffer win)))
                            (window-list nil 'nomini)))
           (parent (or (minibuffer-selected-window) (selected-window)))
           (tr--preview-evaluating t)
           captured
           value)
      (let ((stub (lambda (buffer &rest _)
                    (setq captured (get-buffer buffer))
                    nil)))
        (advice-add 'display-buffer :override stub)
        (unwind-protect
            (with-selected-window parent
              (condition-case nil
                  (setq value (eval (plist-get stop :form) t))
                (error nil)))
          (advice-remove 'display-buffer stub)))
      (dolist (buf (buffer-list))
        (unless (or (assq buf buffers) (memq buf tr--preview-created))
          (push buf tr--preview-created)))
      (let ((win (tr--preview-pick-window windows))
            (buf (tr--preview-pick-buffer buffers)))
        (cond ((buffer-live-p value) (cons value 1))
              ((and (markerp value) (marker-buffer value))
               (cons (marker-buffer value) (marker-position value)))
              ((buffer-live-p captured) (cons captured 1))
              (win (cons (window-buffer win) (window-point win)))
              (buf (cons buf 1))
              (t nil))))))

(defvar tr--preview-last nil
  "Candidate whose preview is currently shown, so it is not re-evaluated.")

(defun tr--preview-target (stop)
  "Return a preview for STOP: a (BUFFER . POSITION) cons or a string.
A `:preview' of t means the stop is safe to run, so the body is evaluated
and its landing place is previewed; a `:preview' function is called with
STOP; otherwise visit-shaped forms are recognised, and anything else shows
the form itself.  The body is evaluated only when the stop says it is safe."
  (let* ((custom (plist-get stop :preview))
         (form (plist-get stop :form))
         (hit (cond
               ((eq custom t) (tr--preview-eval stop))
               ((functionp custom) (funcall custom stop))
               ((pcase form
                  (`(tr-visit-buffer (quote ,spec)) (tr--preview-spec-target spec))
                  (`(find-file ,(and (pred stringp) file))
                   (tr--preview-spec-target file))
                  (`(switch-to-buffer ,(and (pred stringp) name))
                   (tr--preview-spec-target name))
                  (_ nil)))
               (t nil))))
    (cond (hit hit)
          (t (concat "Will run:\n\n" (pp-to-string form))))))

(defun tr--preview-update ()
  "Preview the stop belonging to the current completion candidate.
Never signals, so `post-command-hook' cannot drop it."
  (ignore-errors
    (let* ((cand (tr--preview-candidate))
           (cell (and cand (cdr (assoc cand tr--preview-table)))))
      (unless (equal cand tr--preview-last)
        (setq tr--preview-last cand)
        (when (eq (car-safe cell) 'stop)
          (tr--preview-show (tr--preview-target (cadr cell))))))))

(defun tr--preview-setup ()
  "Arrange for live previews inside the minibuffer."
  (setq tr--preview-last nil
        tr--preview-created nil)
  (add-hook 'post-command-hook #'tr--preview-update 90 t)
  (tr--preview-update))

(defun tr--preview-candidate ()
  "Return the candidate vertico highlights, else the minibuffer text."
  (cond ((fboundp 'vertico--candidate) (vertico--candidate))
        (t (minibuffer-contents-no-properties))))

;;;; Picking stops

(defcustom tr-pick-stop-show-end t
  "When nil, `tr-pick-stop' hides its \".. (end tour)\" entry.
Only the outermost entry is affected; the \".. (up to PARENT)\" entry of a
sub-tour is always shown.  A tour's own `:end' key overrides this."
  :type 'boolean)

(defun tr-pick-stop ()
  "Pick a stop of the current tour and run it.
The \"..\" entry moves to the parent tour's menu, or ends the tour when
already at the outermost level.  The candidate under point is previewed."
  (interactive)
  (unless tr--stack (user-error "No tour in progress"))
  (tr--preview-window-get)
  (let (cell)
    (unwind-protect
        (catch 'tr-pick-stop-done
          (let* ((frame (car tr--stack))
                 (name (car frame))
                 (stops (tr--stops name))
                 (cells (let ((i 0) out)
                          (dolist (s stops (nreverse out))
                            (push (cons (plist-get s :label)
                                        (list 'stop s (setq i (1+ i))))
                                  out))))
                 (table (if (or (cdr tr--stack) (tr--show-end-p name))
                            (cons (cons (if (cdr tr--stack)
                                            (format ".. (up to %s)" (caadr tr--stack))
                                          ".. (end tour)")
                                        '(up))
                                  cells)
                          cells))
                 (annot (lambda (cand)
                          (let ((c (cdr (assoc cand table))))
                            (pcase c
                              (`(stop ,stop ,pos)
                               (format "  %d/%d  %s" pos (length stops)
                                       (tr--form-preview
                                        (plist-get stop :form))))
                              (_ "")))))
                 (tr--preview-table table)
                 (minibuffer-setup-hook
                  (cons #'tr--preview-setup minibuffer-setup-hook))
                 (choice (completing-read
                          (format "%s stop: " name)
                          (lambda (str pred action)
                            (if (eq action 'metadata)
                                `(metadata (category . tr-stop)
                                           (annotation-function . ,annot))
                              (complete-with-action action table str pred)))
                          nil t)))
            (setq cell (cdr (assoc choice table)))
            (throw 'tr-pick-stop-done nil)))
      (tr--preview-teardown))
    (pcase (car-safe cell)
      ('up (unless (tr--up-one) (tr-end-tour)))
      ('stop (tr--run-at (1- (caddr cell)))))))

(defun tr-back-tour ()
  "Go up one level of nesting and show the parent tour's stop menu."
  (interactive)
  (unless (cdr tr--stack) (user-error "Already at the outermost tour"))
  (tr--up-one)
  (tr-pick-stop))

;;;; Picking tours

(defun tr--listed (nodes)
  "Return every tour name mentioned in menu NODES."
  (let (acc)
    (dolist (node nodes acc)
      (cond ((stringp node) (push node acc))
            ((consp node) (setq acc (append (tr--listed (cdr node)) acc)))))))

(defun tr--menu-root ()
  "Return the top level of the tour menu."
  (let (all)
    (maphash (lambda (k _) (push k all)) tr--tours)
    (setq all (sort all #'string<))
    (cond
     ((null tr-tour-menu) all)
     (t
      (let ((others
             (when tr-menu-show-unlisted
               (let ((listed (tr--listed tr-tour-menu))
                     (acc nil))
                 (dolist (k all (nreverse acc))
                   (unless (member k listed) (push k acc)))))))
        (append tr-tour-menu
                (and others (list (cons "Other tours" others)))))))))

(defun tr--menu-entries (nodes)
  "Return an alist of DISPLAY . (KIND . VALUE) for menu level NODES."
  (let (out)
    (dolist (node nodes (nreverse out))
      (cond ((stringp node)
             (push (cons node (cons 'tour node)) out))
            ((consp node)
             (push (cons (concat (car node) "/") (cons 'group (cdr node)))
                   out))))))

(defun tr--tour-annotation (name)
  "Return a right-hand annotation for the tour named NAME."
  (let ((tour (gethash name tr--tours)))
    (cond ((null tour) "  (undefined)")
          (t (let ((n (length (plist-get tour :stops))))
               (format "  %d stop%s" n (if (= n 1) "" "s")))))))

(defun tr--menu-read (nodes)
  "Read one choice from the menu stack NODES, whose car is the current level."
  (let* ((up (cdr nodes))
         (entries (tr--menu-entries (car nodes)))
         (table (if up (cons (cons ".." (cons 'up nil)) entries) entries))
         (annot (lambda (cand)
                  (let ((cell (cdr (assoc cand table))))
                    (pcase cell
                      (`(tour . ,name) (tr--tour-annotation name))
                      (`(group . ,kids)
                       (format "  %d entr%s" (length kids)
                               (if (= 1 (length kids)) "y" "ies")))
                      (_ ""))))))
    (cdr (assoc (completing-read
                 (if up "Tour (.. goes up): " "Tour: ")
                 (lambda (str pred action)
                   (if (eq action 'metadata)
                       `(metadata (category . tr-tour)
                                  (annotation-function . ,annot))
                     (complete-with-action action table str pred)))
                 nil t)
                table))))

(defun tr-pick-tour ()
  "Read a tour name from the hierarchical menu, going up and down freely."
  (interactive)
  (unless (> (hash-table-count tr--tours) 0) (user-error "No tours defined"))
  (let ((nodes (list (tr--menu-root))))
    (catch 'tr-picked
      (while t
        (pcase (tr--menu-read nodes)
          (`(up . ,_)
           (if (cdr nodes) (pop nodes) (throw 'tr-picked nil)))
          (`(group . ,kids) (push kids nodes))
          (`(tour . ,name) (throw 'tr-picked name))
          (_ (throw 'tr-picked nil)))))))

;;;; Beginning tours

(defun tr--start-index (name start)
  "Translate START (1-based number, label, or nil) into an index for NAME."
  (let ((stops (tr--stops name)))
    (cond ((null start) 0)
          ((integerp start)
           (max 0 (min (1- start) (1- (length stops)))))
          ((stringp start)
           (or (let ((i 0) found)
                 (dolist (s stops found)
                   (when (equal (plist-get s :label) start) (setq found i))
                   (setq i (1+ i))))
               0))
          (t 0))))

(defcustom tr-begin-in-menu nil
  "When non-nil, `tr-begin-tour' opens the stop menu instead of running stop 1.
A tour may override this with a `:menu' key in its plist."
  :type 'boolean)

(defcustom tr-buffer-tour-menus t
  "When non-nil, `tr-buffer-tour' marks its tours to start with the stop menu.
This gives buffer tours the `beframed' feel: you pick a buffer rather than
being dropped into the first one."
  :type 'boolean)

(defun tr--menu-on-start-p (name)
  "Non-nil if starting the tour NAME should open its stop menu."
  (let ((tour (gethash name tr--tours)))
    (if (plist-member tour :menu)
        (plist-get tour :menu)
      tr-begin-in-menu)))

(defun tr-begin-tour (tour &optional start &rest path)
  "Start TOUR at START; PATH descends into nested tours in order.
TOUR is a tour plist or a registered name.  START is a 1-based index or a
stop label.  Each element of PATH is a sub-tour name, or a (NAME . INDEX)
cons giving a 0-based index.  Returns the index the outermost frame is on."
  (let ((name (if (stringp tour) tour (plist-get tour :name))))
    (unless (tr--stops name) (user-error "No such tour: %s" name))
    (unless tr--origin                 ; only the outermost start records one
      (setq tr--origin (list (current-buffer) (point))))
    (setq tr--stack (list (cons name (tr--start-index name start)))
          tr--current-tour name)
    (dolist (step path)
      (push (cons (if (consp step) (car step) step)
                  (if (consp step) (cdr step) 0))
            tr--stack)
      (setq tr--current-tour (caar tr--stack)))
    (if (and (null start) (null path) (tr--menu-on-start-p name))
        (tr-pick-stop)
      (tr--run-current-stop))
    (and tr--stack (cdr (car tr--stack)))))

(defun tr-discontinue-tour ()
  "Forget the current tour without moving point.
Unlike `tr-end-tour', the origin is discarded rather than jumped to."
  (interactive)
  (setq tr--stack nil
        tr--current-tour nil
        tr--origin nil)
  (when (called-interactively-p 'interactive)
    (message "Tour discontinued")))

(defun tr-take-tour (&optional tour start)
  "Choose a tour from the menu and start it, optionally at START.
START comes from the prefix argument as a 1-based stop number."
  (interactive (list (tr-pick-tour) current-prefix-arg))
  (tr-begin-tour (or tour (tr-pick-tour)) start))

;;;; Defining tours

(defun tr--eager-p (form)
  "Non-nil if FORM is a bare `tr-plan-tour' call to be planned immediately."
  (and (consp form) (eq (car form) tr--plan-tour-head)))

(defun tr--split-stops (args)
  "Split ARGS into (STOPS . KEYWORDS).
STOPS is a list of (LABEL FORM) lists, read until the first keyword.  LABEL
and FORM are forms; neither is evaluated here.  Signals `user-error' when a
stop is missing its label or its action form."
  (let (stops)
    (while (and args (not (keywordp (car args))))
      (let ((label (pop args)))
        (when (tr--eager-p label)
          (user-error "Missing label before nested tour at %S" label))
        (when (or (null args) (keywordp (car args)))
          (user-error "Stop %S has no action form" label))
        (push (list label (pop args)) stops)))
    (cons (nreverse stops) args)))

(defun tr--stop-form (pair)
  "Return code building a stop plist from PAIR, a (LABEL FORM) list.
PAIR must have exactly two elements.  A bare cons such as (\"L\" . (ignore))
is rejected, because it is indistinguishable from (\"L\" ignore) and would
silently store `ignore' rather than `(ignore)' as the action."
  (unless (and (proper-list-p pair) (= 2 (length pair)))
    (user-error "Malformed stop %S: expected a (LABEL FORM) list" pair))
  `(list :label ,(car pair)
         :form ,(if (tr--eager-p (cadr pair))
                    `(list 'quote ,(cadr pair))
                  `(quote ,(cadr pair)))))

(defun tr--keyword-code (rest)
  "Return list-building code for the keyword pairs in REST, except :name."
  (let (out)
    (while rest
      (unless (eq (car rest) :name)
        (push (car rest) out)
        (push (cadr rest) out))
      (setq rest (cddr rest)))
    (nreverse out)))

(defmacro tr-plan-tour (&rest args)
  "Register a tour built from alternating label forms and action forms.
Keywords at the end:

  :name      Name for the tour; defaults to a hash of the stop data.
  :on-error  Default error policy for the tour's stops.

Action forms are not evaluated now.  A bare `tr-plan-tour' action is planned
now and stored as data.  Returns the tour plist."
  (declare (indent 0) (debug (&rest form)))
  (let* ((split (tr--split-stops args))
         (stops (car split))
         (rest (cdr split))
         (hash (substring (secure-hash 'sha1 (prin1-to-string stops)) 0 8)))
    `(tr--register-tour
      (list :name (or ,(plist-get rest :name) ,hash)
            ,@(tr--keyword-code rest)
            :stops (list ,@(mapcar #'tr--stop-form stops))))))

(defmacro tr-stop (label form &rest kw)
  "Build a single stop plist labelled LABEL running FORM.
KW may hold `:on-error' and `:preview'."
  (declare (indent 2))
  `(list :label ,label
         :form ',form
         :on-error ,(plist-get kw :on-error)
         :preview  ,(plist-get kw :preview)))

;;;; Editing the registry

(defun tr-add-tour (label form &optional name)
  "Append a stop labelled LABEL running FORM to the tour named NAME."
  (interactive (list (read-string "Stop label: ")
                     (read (read-string "Form: "))
                     nil))
  (let* ((name (or name tr--current-tour (tr--read-tour-name)))
         (tour (or (gethash name tr--tours) (list :name name)))
         (stops (append (plist-get tour :stops)
                        (list (list :label label :form form)))))
    (tr--register-tour (plist-put tour :stops stops))
    (message "Added stop to tour %s" name)))

(defun tr-nest-tour (parent child &optional index)
  "Insert into tour PARENT a stop that takes tour CHILD, at INDEX.
With no INDEX the stop goes at the end."
  (interactive (list (tr--read-tour-name "Parent tour: ")
                     (tr--read-tour-name "Sub-tour: ")
                     nil))
  (let ((p (gethash parent tr--tours))
        (c (gethash child tr--tours)))
    (unless p (user-error "No such tour: %s" parent))
    (unless c (user-error "No such tour: %s" child))
    (let* ((stop (list :label child :form (list 'quote c)))
           (stops (if index
                      (tr--insert-at (plist-get p :stops) index stop)
                    (append (plist-get p :stops) (list stop)))))
      (tr--register-tour (plist-put p :stops stops))
      parent)))

(defun tr--stop-nests-p (stop name)
  "Non-nil if STOP is a nesting stop for the tour named NAME."
  (let ((form (plist-get stop :form)))
    (and (eq (car-safe form) 'quote)
         (tr--tour-p (cadr form))
         (equal (plist-get (cadr form) :name) name))))

(defun tr--raise-stops (stops child)
  "Inline CHILD's stops into STOPS, replacing nesting stops for CHILD."
  (let (changed out)
    (dolist (stop stops)
      (if (tr--stop-nests-p stop (plist-get child :name))
          (progn
            (setq changed t)
            (dolist (s (plist-get child :stops))
              (setq out (append out (list s)))))
        (setq out (append out (list stop)))))
    (if changed out stops)))

(defun tr-raise-tour (name)
  "Inline the stops of tour NAME wherever another tour nests it as data."
  (interactive (list (tr--read-tour-name)))
  (let ((child (gethash name tr--tours))
        changed)
    (unless child (user-error "No such tour: %s" name))
    (maphash (lambda (_pname tour)
               (let ((new (tr--raise-stops (plist-get tour :stops) child)))
                 (unless (eq new (plist-get tour :stops))
                   (push (plist-put (copy-sequence tour) :stops new)
                         changed))))
             tr--tours)
    (if (null changed)
        (user-error "No tour nests %s" name)
      (mapc #'tr--register-tour changed)
      (message "Raised %s into %d tour(s)" name (length changed)))))

(defun tr-remove-tour (name)
  "Remove the tour named NAME from the registry and, if it exists, its file."
  (interactive (list (tr--read-tour-name)))
  (unless (gethash name tr--tours) (user-error "No such tour: %s" name))
  (remhash name tr--tours)
  (let ((file (tr--tour-file name)))
    (when (and (file-exists-p file)
               (yes-or-no-p (format "Delete %s too? " file)))
      (delete-file file)))
  (message "Removed tour %s" name))

;;;; Editing a tour as a sexp

(defvar-local tr--edit-tour-name nil
  "Name of the tour being edited by `tr-edit-tour'.")

(defun tr-commit-tour ()
  "Register the tour plist held in the current `tr-edit-tour' buffer."
  (interactive)
  (unless tr--edit-tour-name (user-error "Not editing a tour"))
  (let ((tour (save-excursion
                (goto-char (point-min))
                (read (current-buffer)))))
    (unless (tr--tour-p tour)
      (user-error "Buffer does not hold a tour plist"))
    (tr--register-tour (plist-put tour :name tr--edit-tour-name))
    (message "Committed tour %s" tr--edit-tour-name)))

(defun tr-edit-tour (name)
  "Open the tour named NAME as a sexp to edit and commit with \\`C-c C-c'."
  (interactive (list (tr--read-tour-name)))
  (let ((tour (gethash name tr--tours)))
    (unless tour (user-error "No such tour: %s" name))
    (with-current-buffer (get-buffer-create (format "*tour: %s*" name))
      (erase-buffer)
      (emacs-lisp-mode)
      (pp tour (current-buffer))
      (goto-char (point-min))
      (setq tr--edit-tour-name name)
      (local-set-key (kbd "C-c C-c") #'tr-commit-tour))
    (pop-to-buffer (format "*tour: %s*" name))))

;;;; Persistence

(defun tr-write-tour (&optional tour file)
  "Write TOUR (default: the current tour) to FILE, prompting for FILE."
  (interactive (list (gethash (or tr--current-tour (tr--read-tour-name))
                              tr--tours)
                     nil))
  (unless (tr--tour-p tour) (user-error "No tour to write"))
  (let ((file (or file
                  (read-file-name "Write tour to: " tr-tour-directory nil nil
                                  (concat (plist-get tour :name) ".eld")))))
    (with-temp-file file
      (insert ";; -*- mode: emacs-lisp; lexical-binding: t; -*-\n")
      (pp tour (current-buffer)))
    file))

(defun tr-save-tour (name)
  "Write the tour named NAME into `tr-tour-directory'."
  (interactive (list (tr--read-tour-name)))
  (let ((tour (gethash name tr--tours)))
    (unless tour (user-error "No such tour: %s" name))
    (make-directory tr-tour-directory t)
    (tr-write-tour tour (tr--tour-file name))
    (message "Saved tour %s" name)))

(defun tr-load-tours ()
  "Read every *.eld file in `tr-tour-directory' into the registry."
  (interactive)
  (when (file-directory-p tr-tour-directory)
    (dolist (file (directory-files tr-tour-directory t "\\.eld\\'"))
      (condition-case err
          (with-temp-buffer
            (insert-file-contents file)
            (goto-char (point-min))
            (let ((tour (read (current-buffer))))
              (if (tr--tour-p tour)
                  (tr--register-tour tour)
                (display-warning 'touring
                                 (format "%s does not hold a tour" file)))))
        (error (display-warning 'touring
                                (format "Cannot read %s: %s"
                                        file (error-message-string err))))))
    tr--tours))

;;;; Buffer tours

;;;###autoload
(defun tr-switch-tour (name)
  "Replace any tour in progress with tour NAME and open its stop menu.
The frame does not move: the replaced tour's origin is discarded, and ending
NAME returns to wherever you stood when you invoked this.

The stop menu always appears, whatever `tr-begin-in-menu',
`tr-buffer-tour-menus' or the tour's own `:menu' key say.  That, plus the
in-place replacement, is what makes this usable as a persistent switcher for
tours whose stops are buffers -- no trip through `tr-take-tour', and no
prefix argument to suppress the menu."
  (interactive (list (tr--read-tour-name "Switch to: ")))
  (tr-discontinue-tour)
  (let ((tr-begin-in-menu t))
    (tr-begin-tour name)))

;;;###autoload
(defun tr-switch-tour-dwim (&optional arg)
  "Show the stop menu for the tour in progress, or pick a new one to start.

With no prefix argument and a tour in progress, the stop menu for the
innermost frame opens in place.  Nothing is restarted, so a sub-tour you have
stepped into stays current, the originating tour keeps its position, and
`tr-end-tour' still returns you to where the tour began.

With a prefix argument, or when no tour is in progress, a tour is read with
`tr-pick-tour' and started fresh, replacing anything that was running.  A
cancelled picker changes nothing, including leaving a running tour alone."
  (interactive "P")
  (if (and (not arg) tr--stack)
      (tr-pick-stop)
    (let ((name (tr-pick-tour)))
      (when name (tr-switch-tour name)))))

(defun tr--buffer-label (spec)
  "Return a stop label for the buffer SPEC."
  (let* ((what (if (consp spec) (car spec) spec))
         (pos (and (consp spec) (cdr spec)))
         (name (cond ((bufferp what) (buffer-name what))
                     ((stringp what) (file-name-nondirectory what))
                     (t (format "%s" what)))))
    (if pos (format "%s @%d" name pos) name)))

(defun tr-visit-buffer (spec)
  "Switch to SPEC, visiting it first if needed.
SPEC is a buffer, a buffer name, a file name, or (BUFFER-OR-FILE . POSITION)."
  (let* ((pos (and (consp spec) (cdr spec)))
         (what (if (consp spec) (car spec) spec))
         (buffer (cond ((bufferp what) what)
                       ((get-buffer what))
                       (t (find-file-noselect what)))))
    (switch-to-buffer buffer)
    (when pos (goto-char (min pos (point-max))))))

(defvar-local tr--edit-specs nil
  "Buffer specs being edited.")

(defvar-local tr--edit-index 0
  "Index of the selected spec in the buffer list editor.")

(defvar-local tr--edit-result nil
  "Specs accepted by the buffer list editor.")

(defvar-local tr--edit-done nil
  "Non-nil once the buffer list editor was accepted.")

(defun tr--buffer-list-render ()
  "Redraw the buffer tour editor."
  (let ((inhibit-read-only t))
    (erase-buffer)
    (insert (propertize "Buffer Tour\n\n" 'face 'bold))
    (insert "  a add buffer   f add file     d delete\n"
            "  n/p or arrows choose    M-n/M-p reorder\n"
            "  RET or C-c C-c accept         q cancel\n\n")
    (if (null tr--edit-specs)
        (insert (propertize "  (empty)\n" 'face 'shadow))
      (let ((idx 0))
        (dolist (spec tr--edit-specs)
          (insert (if (= idx tr--edit-index) "> " "  ")
                  (format "%2d  %s\n" (1+ idx) (tr--buffer-label spec)))
          (setq idx (1+ idx)))))
    (goto-char (point-min))
    (set-buffer-modified-p nil)))

(defun tr-buffer-list-add-buffer ()
  "Add a live buffer to the list being edited."
  (interactive)
  (let ((choice (completing-read
                 "Buffer: " (mapcar #'buffer-name (buffer-list)) nil t)))
    (setq tr--edit-specs (append tr--edit-specs (list choice))
          tr--edit-index (1- (length tr--edit-specs)))
    (tr--buffer-list-render)))

(defun tr-buffer-list-add-file ()
  "Add a file to the list being edited."
  (interactive)
  (let ((file (read-file-name "File: ")))
    (setq tr--edit-specs (append tr--edit-specs (list file))
          tr--edit-index (1- (length tr--edit-specs)))
    (tr--buffer-list-render)))

(defun tr-buffer-list-delete ()
  "Remove the selected entry from the list being edited."
  (interactive)
  (unless tr--edit-specs (user-error "The list is empty"))
  (setq tr--edit-specs (tr--list-delete tr--edit-specs tr--edit-index))
  (setq tr--edit-index (max 0 (min tr--edit-index
                                  (1- (length tr--edit-specs)))))
  (tr--buffer-list-render))

(defun tr-buffer-list-next ()
  "Select the next entry."
  (interactive)
  (when (< tr--edit-index (1- (length tr--edit-specs)))
    (setq tr--edit-index (1+ tr--edit-index))
    (tr--buffer-list-render)))

(defun tr-buffer-list-prev ()
  "Select the previous entry."
  (interactive)
  (when (> tr--edit-index 0)
    (setq tr--edit-index (1- tr--edit-index))
    (tr--buffer-list-render)))

(defun tr-buffer-list-move-up ()
  "Move the selected entry one place up."
  (interactive)
  (when (> tr--edit-index 0)
    (setq tr--edit-specs (tr--list-move tr--edit-specs tr--edit-index
                                        (1- tr--edit-index))
          tr--edit-index (1- tr--edit-index))
    (tr--buffer-list-render)))

(defun tr-buffer-list-move-down ()
  "Move the selected entry one place down."
  (interactive)
  (when (< tr--edit-index (1- (length tr--edit-specs)))
    (setq tr--edit-specs (tr--list-move tr--edit-specs tr--edit-index
                                        (1+ tr--edit-index))
          tr--edit-index (1+ tr--edit-index))
    (tr--buffer-list-render)))

(defun tr-buffer-list-finish ()
  "Accept the list being edited."
  (interactive)
  (setq tr--edit-result (copy-sequence tr--edit-specs)
        tr--edit-done t)
  (exit-recursive-edit))

(defun tr-buffer-list-abort ()
  "Abandon the list being edited."
  (interactive)
  (setq tr--edit-done nil)
  (exit-recursive-edit))

(defvar tr-buffer-list-mode-map (make-sparse-keymap)
  "Keymap for `tr-buffer-list-mode'.")

(define-derived-mode tr-buffer-list-mode special-mode "Tour:Buffers"
  "Major mode for editing the buffer list of a buffer tour.

\\{tr-buffer-list-mode-map}"
  (setq truncate-lines t))

(set-keymap-parent tr-buffer-list-mode-map special-mode-map)

(dolist (binding
         '(("a" . tr-buffer-list-add-buffer)
           ("f" . tr-buffer-list-add-file)
           ("d" . tr-buffer-list-delete)
           ("n" . tr-buffer-list-next)
           ("p" . tr-buffer-list-prev)
           ("<down>" . tr-buffer-list-next)
           ("<up>" . tr-buffer-list-prev)
           ("M-n" . tr-buffer-list-move-down)
           ("M-p" . tr-buffer-list-move-up)
           ("S-<down>" . tr-buffer-list-move-down)
           ("S-<up>" . tr-buffer-list-move-up)
           ("RET" . tr-buffer-list-finish)
           ("C-c C-c" . tr-buffer-list-finish)
           ("q" . tr-buffer-list-abort)
           ("C-c C-k" . tr-buffer-list-abort)))
  (define-key tr-buffer-list-mode-map (kbd (car binding)) (cdr binding)))

(defun tr--buffer-list-edit (&optional initial)
  "Edit a list of buffer specs.  Return the list, or nil if aborted."
  (let ((buf (get-buffer-create "*Tour Buffers*")))
    (with-current-buffer buf
      (tr-buffer-list-mode)
      (setq tr--edit-specs (copy-sequence initial)
            tr--edit-index 0
            tr--edit-result nil
            tr--edit-done nil)
      (tr--buffer-list-render))
    (pop-to-buffer buf)
    (unwind-protect
        (progn
          (recursive-edit)
          (with-current-buffer buf
            (and tr--edit-done tr--edit-result)))
      (when (buffer-live-p buf) (kill-buffer buf)))))

(defcustom tr-buffer-tour-hide-end t
  "When non-nil, `tr-buffer-tour' tours hide the \".. (end tour)\" entry.
End such a tour with `tr-end-tour' instead, which is also what `beframed'
users expect: the menu is for moving, not for terminating."
  :type 'boolean)

(defun tr--show-end-p (name)
  "Non-nil if the stop menu for the tour NAME should offer \".. (end tour)\".
A tour's `:end' key wins, including an explicit nil; otherwise
`tr-pick-stop-show-end'."
  (let ((tour (gethash name tr--tours)))
    (if (plist-member tour :end)
        (plist-get tour :end)
      tr-pick-stop-show-end)))

(defun tr-create-buffer-tour (name buffers)
  "Register a buffer tour called NAME that visits BUFFERS in order.
BUFFERS is a list of buffer objects, buffer names, file names, or
\(BUFFER-OR-FILE . POSITION) conses.

Interactively, read NAME, then edit the list in a dedicated buffer: \\`a'
adds a live buffer, \\`f' adds a file, \\`d' removes, \\`M-p'/\\`M-n' reorder,
and \\`C-c C-c' accepts."
  (interactive
   (cons (read-string "Buffer tour name: ")
         (list (or (tr--buffer-list-edit)
                   (user-error "No buffers added")))))
  (when (null buffers) (user-error "No buffers given"))
  (tr--register-tour
   (append (list :name name)
           (and tr-buffer-tour-menus (list :menu t))
           (and tr-buffer-tour-hide-end (list :end nil))
           (list :stops (mapcar (lambda (spec)
                                  (list :label (tr--buffer-label spec)
                                        :form (list 'tr-visit-buffer
                                                    (list 'quote spec))))
                                buffers)))))

(defconst tr-example-ovals
  (concat "      .----------.\n"
          "    /              \\\n"
          "   |                |\n"
          "   |                |\n"
          "    \\              /\n"
          "      '----------'")
  "First step of the owl meme: just the ovals.")

(defconst tr-example-owl
  (concat "      .----------.\n"
          "    /  ^        ^  \\\n"
          "   |  (o)      (o)  |\n"
          "   |        \\/      |\n"
          "    \\      /  \\    /\n"
          "      '----------'\n"
          "      .----------.\n"
          "    /  |  \\  /  |  \\\n"
          "   |   |   \\/   |   |\n"
          "   |   |        |   |\n"
          "    \\   \\      /   /\n"
          "      '----------'\n"
          "       ||      ||")
  "Second step: the rest of the owl, same footprint as the ovals.")

(provide 'touring)
;;; touring.el ends here
