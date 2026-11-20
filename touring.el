(require 'sha1)

(defvar tr--tours (make-hash-table :test #'equal)
  "Registry of tours by name.")

(defun tr--register-tour (tour)
  "Install TOUR in the registry, returning it."
  (puthash (plist-get tour :name) tour tr--tours)
  tour)

(defun tr--tour-p (x)
  (and (listp x) (plist-member x :stops)))

(defun tr--stop (label form &optional on-error)
  (list :label label :form form :on-error on-error))

(defmacro tr-stop (label form &rest kw)
  "Build a single stop plist."
  (declare (indent 2))
  `(tr--stop ,label ',form ,(plist-get kw :on-error)))

(defun tr--split-stops (args)
  "Split ARGS into (STOPS . KEYWORDS); alternating label/action until a keyword."
  (let (stops)
    (while (and args (not (keywordp (car args))))
      (let ((label (pop args)))
        (push (cons label (pop args)) stops)))
    (cons (nreverse stops) args)))

(defun tr--eager-p (form)
  (and (consp form) (eq (car form) 'tr-plan-tour)))

(defmacro tr-plan-tour (&rest args)
  (declare (indent 0) (debug (&rest form)))
  (let* ((split (tr--split-stops args))
         (stops (car split))
         (kw    (cdr split))
         (name-form (plist-get kw :name))
         (err-form  (plist-get kw :on-error))
         (hash (secure-hash 'sha1 (prin1-to-string stops))))
    `(tr--register-tour
      (list :name (or ,name-form ,hash)
            :on-error ,err-form
            :stops (list ,@(mapcar
                (lambda (pair)
                  `(list :label ,(car pair)
                         :form ,(if (tr--eager-p (cdr pair))
                                    `(list 'quote ,(cdr pair))   ; plan now, run later
                                  `(quote ,(cdr pair)))))
                stops))
            :parent tr--current-tour))))

;;;###autoload
(defcustom tr-tour-menu nil
  "Hierarchical menu for `tr-pick-tour'.
Each entry is a tour name (string) or (LABEL . CHILDREN).  When nil,
all registered tours are offered flat."
  :type '(repeat (choice (string :tag "Tour")
                         (cons :tag "Group" string (repeat sexp)))))

(defcustom tr-menu-show-unlisted t
  "When non-nil, append an \"Other tours\" group of tours missing from `tr-tour-menu'."
  :type 'boolean)

(defvar tr--current-tour nil "Name of the tour currently being taken.")
(defvar tr--stack nil "List of (TOUR-NAME . INDEX) frames, innermost first.")

(defun tr--listed (node)
  (let (acc)
    (dolist (e node acc)
      (cond ((stringp e) (push e acc))
            ((consp e) (setq acc (append (tr--listed (cdr e)) acc)))))))

(defun tr--menu-root ()
  (let ((others (when (and tr-tour-menu tr-menu-show-unlisted)
                  (let (acc)
                    (maphash (lambda (k _)
                               (unless (member k (tr--listed tr-tour-menu))
                                 (push k acc)))
                             tr--tours)
                    (sort acc #'string<)))))
    (cond (tr-tour-menu (append tr-tour-menu
                                (and others (list (cons "Other tours" others)))))
          (t (let (all) (maphash (lambda (k _) (push k all)) tr--tours)
               (sort all #'string<))))))

(defun tr--menu-entries (node)
  "Alist of DISPLAY . (KIND . VALUE) for menu NODE."
  (let (out)
    (dolist (e node (nreverse out))
      (cond ((stringp e) (push (cons e (cons 'tour e)) out))
            ((consp e)   (push (cons (concat (car e) "/")
                                     (cons 'group (cdr e)))
                               out))))))

(defun tr--menu-read (nodes)
  "Read one choice from menu NODES (a stack, car = current level)."
  (let* ((table (tr--menu-entries (car nodes)))
         (up (cdr nodes))
         (table (if up (cons (cons ".." (cons 'up nil)) table) table))
         (annot (lambda (cand)
                  (pcase (cdr (assoc cand table))
                    (`(tour . ,name)
                     (let ((n (tr--tour-stop-count name)))
                       (if n (format "  %d stop%s" n (if (= n 1) "" "s"))
                         "  (unregistered)")))
                    (`(group . ,kids)
                     (format "  %d entr%s" (length kids) (if (= 1 (length kids)) "y" "ies")))
                    (_ "")))))
    (cdr (assoc (completing-read
                 (if up "Tour (.. = up): " "Tour: ")
                 (lambda (str pred action)
                   (if (eq action 'metadata)
                       `(metadata (category . tr-tour)
                                  (annotation-function . ,annot))
                     (complete-with-action action table str pred)))
                 nil t)
                table))))

(defun tr-pick-tour ()
  "Read a tour name from the hierarchical menu, ascending and descending freely."
  (interactive)
  (let ((nodes (list (tr--menu-root))))
    (catch 'tr-pick
      (while t
        (pcase (tr--menu-read nodes)
          (`(up . ,_) (pop nodes))
          (`(group . ,kids) (push kids nodes))
          (`(tour . ,name) (throw 'tr-pick name))
          (_ (throw 'tr-pick nil)))))))

;;;###autoload
(defun tr-take-tour (&optional tour stop)
  "Pick TOUR (or prompt) and begin it at STOP (a numeric prefix index)."
  (interactive (list (tr-pick-tour) current-prefix-arg))
  (tr-begin-tour (or tour (tr-pick-tour)) stop))

(defcustom tr-prev-scope 'linear
  "Where `tr-prev-stop' goes when leaving a sub-tour at its first stop.
`linear' backs up to the parent stop preceding the one that spawned this
sub-tour, then rewinds into the deepest last stop there.  `last' goes to
the parent tour's final stop instead (what you get if sub-tours are always
a tour's last stop)."
  :type '(choice (const linear) (const last)))

(defvar tr--max-back-depth 32
  "Guard against a tour whose sub-tour chain loops back on itself.")

(defun tr--run-at (index)
  "Position the innermost frame at INDEX and run that stop."
  (setcdr (car tr--stack) index)
  (tr--run-current-stop))

(defun tr--rewind-deep ()
  "Rewind the innermost tour, and each sub-tour its run enters, to the end."
  (let ((depth 0) (more t))
    (while (and more tr--stack (< depth tr--max-back-depth))
      (setq depth (1+ depth))
      (let ((last (1- (length (tr--stops (caar tr--stack))))))
        (if (< last 0)
            (setq more nil)
          (let ((n (length tr--stack)))
            (tr--run-at last)
            (setq more (> (length tr--stack) n))))))))

(defun tr-prev-stop ()
  "Move to the previous stop, walking backwards through the whole tree.
Re-runs the previous stop's body; a sub-tour is entered at its deepest
last stop rather than at its first."
  (interactive)
  (unless tr--stack (user-error "No tour in progress"))
  (let ((frame (car tr--stack)))
    (cond
     ((> (cdr frame) 0)
      (tr--run-at (1- (cdr frame))))
     ((or (null (cdr tr--stack))
          (<= (cdr (cadr tr--stack)) 0))
      (message "Already at the first stop"))
     (t
      (tr--up-one)                      ; parent frame, still at the spawning index
      (tr--run-at (1- (cdr (car tr--stack))))
      (tr--rewind-deep)))))

;;;###autoload
(defun tr-pick-stop ()
  "Pick a stop of the current tour and run it.
The \"..\" entry moves to the parent tour's menu (or ends the tour at the top)."
  (interactive)
  (unless tr--stack (user-error "No tour in progress"))
  (catch 'tr-pick-done
    (while t
      (let* ((frame (car tr--stack))
             (name (car frame))
             (stops (tr--stops name))
             (cells (let ((i 0) out)
                      (dolist (s stops (nreverse out))
                        (push (cons (plist-get s :label) (list 'stop s (setq i (1+ i))))
                              out))))
             (table (cons (cons (if (cdr tr--stack)
                                    (concat ".. (" (caar (cdr tr--stack)) ")")
                                  ".. (end tour)")
                                '(up))
                          cells))
             (annot (lambda (cand)
                      (let ((cell (cdr (assoc cand table))))
                        (pcase (car cell)
                          ('stop (format "  %d/%d  %s" (caddr cell) (length stops)
                                         (tr--form-preview (plist-get (cadr cell) :form))))
                          (_ ""))))))
        (let* ((choice (completing-read
                        (format "%s stop: " name)
                        (lambda (str pred action)
                          (if (eq action 'metadata)
                              `(metadata (category . tr-stop)
                                         (annotation-function . ,annot))
                            (complete-with-action action table str pred)))
                        nil t))
               (cell (cdr (assoc choice table))))
          (if (eq (car cell) 'up)
              (unless (tr--up-one) (tr-end-tour) (throw 'tr-pick-done nil))
            (setcdr frame (1- (caddr cell)))
            (tr--run-current-stop)
            (throw 'tr-pick-done nil)))))))

(defvar tr--stack nil)   ; frames (TOUR-NAME . INDEX), innermost first, INDEX 0-based
(defvar tr--origin nil)  ; (BUFFER POINT) to restore on end

(defun tr--run-stop (stop)
  "Evaluate STOP's form; return its value.  Catches errors per :on-error."
  (condition-case err
      (eval (plist-get stop :form) t)
    (error (tr--prompt-error stop err))))

(defun tr--run-current-stop ()
  "Run the innermost frame's stop.  A tour value descends into it, at stop 0."
  (let* ((frame (car tr--stack))
         (stops (tr--stops (car frame))))
    (cond ((null tr--stack) nil)
          ((>= (cdr frame) (length stops)) (tr--leave-tour))
          (t (let ((v (tr--run-stop (nth (cdr frame) stops))))
               (when (tr--tour-p v)
                 (tr--descend (plist-get v :name) 0)))))))

(defun tr--descend (name &optional index)
  "Push a frame for tour NAME at INDEX (default 0) and run its stop."
  (unless (tr--stops name) (user-error "No such tour: %s" name))
  (push (cons name (or index 0)) tr--stack)
  (setq tr--current-tour name)
  (tr--run-current-stop))

(defun tr--up-one ()
  "Pop to the parent frame.  Non-nil if a parent tour remains."
  (pop tr--stack)
  (when tr--stack (setq tr--current-tour (caar tr--stack)))
  tr--stack)

(defun tr--leave-tour ()
  "Finish the innermost tour; resume the parent after the stop that spawned it."
  (if (tr--up-one)
      (let ((frame (car tr--stack)))
        (setcdr frame (1+ (cdr frame)))
        (tr--run-current-stop))
    (tr-end-tour)))

(defun tr-next-stop ()
  (interactive)
  (unless tr--stack (user-error "No tour in progress"))
  (setcdr (car tr--stack) (1+ (cdar tr--stack)))
  (tr--run-current-stop))

(defcustom tr-prev-scope 'linear
  "Where `tr-prev-stop' goes when leaving a sub-tour at its first stop.
`linear' backs up to the parent stop preceding the one that spawned this
sub-tour, then rewinds into the deepest last stop there.  `last' goes to
the parent tour's final stop instead (what you get if sub-tours are always
a tour's last stop)."
  :type '(choice (const linear) (const last)))

(defvar tr--max-back-depth 32)          ; guard against a tour containing itself

(defun tr--run-at (index)
  "Position the innermost frame at INDEX and run that stop."
  (setcdr (car tr--stack) index)
  (tr--run-current-stop))

(defun tr--rewind-deep ()
  "Rewind the innermost tour, and each sub-tour its run enters, to the end."
  (let ((depth 0) (more t))
    (while (and more tr--stack (< depth tr--max-back-depth))
      (setq depth (1+ depth))
      (let ((last (1- (length (tr--stops (caar tr--stack))))))
        (if (< last 0)
            (setq more nil)
          (let ((n (length tr--stack)))
            (tr--run-at last)
            (setq more (> (length tr--stack) n))))))))

(defun tr-prev-stop ()
  "Move to the previous stop, walking backwards through the whole tree."
  (interactive)
  (unless tr--stack (user-error "No tour in progress"))
  (let ((i (cdar tr--stack)))
    (cond
     ((> i 0) (tr--run-at (1- i)))
     ((null (cdr tr--stack)) (message "Already at the first stop"))
     (t (tr--up-one)                    ; now at the parent frame, still at k
        (tr--run-at (if (eq tr-prev-scope 'linear)
                        (max 0 (1- i))
                      (1- (length (tr--stops (caar tr--stack))))))
        (tr--rewind-deep)))))

(defun tr-back-tour ()
  "Go up one level of nesting and show the parent tour's stop menu."
  (interactive)
  (unless (cdr tr--stack) (user-error "Already at the outermost tour"))
  (tr--up-one)
  (tr-pick-stop))

(defun tr-end-tour ()
  (interactive)
  (when tr--origin
    (switch-to-buffer (car tr--origin))
    (goto-char (cadr tr--origin)))
  (setq tr--stack nil tr--current-tour nil tr--origin nil))

(defun tr-begin-tour (tour &optional start &rest path)
  "Start TOUR at START (0-based index or stop label), side-effect free until then.
Each element of PATH is a sub-tour name, or a (NAME . INDEX) cons, descended into
in order -- for programmatic entry into nested tours."
  (let ((name (if (stringp tour) tour (plist-get tour :name))))
    (unless (tr--stops name) (user-error "No such tour: %s" name))
    (setq tr--origin (list (current-buffer) (point))
          tr--stack (list (cons name (tr--start-index name start)))
          tr--current-tour name)
    (dolist (step path)
      (push (cons (if (consp step) (car step) step)
                  (if (consp step) (cdr step) 0))
            tr--stack)
      (setq tr--current-tour (caar tr--stack)))
    (tr--run-current-stop)))

(provide 'touring)
