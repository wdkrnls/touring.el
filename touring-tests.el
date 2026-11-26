;;; touring-tests.el --- Tests for touring.el  -*- lexical-binding: t; -*-

;; Run with:
;;   emacs -Q --batch -L . -l touring-tests.el \
;;         -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'touring)

(defvar tr-test-log nil
  "Side effects recorded by test stops, most recent first.")

(defmacro tr-test-with-tours (&rest body)
  "Run BODY with a private registry, a clean stack, no prompts, and a log."
  (declare (indent 0))
  `(let ((tr--tours (make-hash-table :test #'equal))
         (tr--stack nil)
         (tr--origin nil)
         (tr--current-tour nil)
         (tr--preview-table nil)
         (tr--preview-window nil)
         (tr--preview-restore nil)
         (tr--preview-last nil)
         (tr--preview-created nil)
         (tr-error-policy 'abort)
         (tr-test-log nil))
     ,@body))

(defmacro tr-test-with-stub (fn value &rest body)
  "Evaluate BODY with FN overridden by VALUE, restoring on exit."
  (declare (indent 2))
  (let ((stub (make-symbol "stub")))
    `(let ((,stub ,value))
       (advice-add ',fn :override ,stub)
       (unwind-protect (progn ,@body)
         (advice-remove ',fn ,stub)))))

(defun tr-test-answers (&rest values)
  "Return a stub that pops successive answers from VALUES, one per call."
  (lambda (&rest _) (prog1 (car values) (setq values (cdr values)))))

(defun tr-test-build-nested ()
  "Register tour A with nested tour B at its second stop.
A is \"a0\", the sub-tour, \"a2\"; B is \"b0\", \"b1\"."
  (tr-plan-tour
   "a0" (setq tr-test-log (cons 'a0 tr-test-log))
   "take-b" (tr-plan-tour
             "b0" (setq tr-test-log (cons 'b0 tr-test-log))
             "b1" (setq tr-test-log (cons 'b1 tr-test-log))
             :name "B")
   "a2" (setq tr-test-log (cons 'a2 tr-test-log))
   :name "A"))

;;;; Planning

(ert-deftest tr-plan-tour-registers-under-its-name ()
  (tr-test-with-tours
    (let ((tour (tr-plan-tour "one" (ignore) "two" (ignore) :name "T")))
      (should (tr--tour-p tour))
      (should (equal (plist-get tour :name) "T"))
      (should (eq (gethash "T" tr--tours) tour))
      (should (= 2 (length (plist-get tour :stops)))))))

(ert-deftest tr-plan-tour-default-name-is-a-stable-hash ()
  (tr-test-with-tours
    (let ((a (tr-plan-tour "one" (ignore)))
          (b (tr-plan-tour "one" (ignore))))
      (should (stringp (plist-get a :name)))
      (should (equal (plist-get a :name) (plist-get b :name))))))

(ert-deftest tr-plan-tour-replaces-a-namesake ()
  (tr-test-with-tours
    (tr-plan-tour "old" (ignore) :name "T")
    (let ((tour (tr-plan-tour "new" (ignore) :name "T")))
      (should (eq (gethash "T" tr--tours) tour))
      (should (equal (plist-get (car (tr--stops "T")) :label) "new"))
      (should (= 1 (hash-table-count tr--tours))))))

(ert-deftest tr-plan-tour-does-not-evaluate-stops ()
  (tr-test-with-tours
    (tr-plan-tour "boom" (setq tr-test-log (cons 'ran tr-test-log)) :name "T")
    (should (null tr-test-log))
    (should (equal (plist-get (car (tr--stops "T")) :form)
                   '(setq tr-test-log (cons 'ran tr-test-log))))))

(ert-deftest tr-plan-tour-resolves-the-name-at-plan-time ()
  "A `:name' form is evaluated where the tour is planned, not where it runs."
  (tr-test-with-tours
    (let ((name "FromLexical"))
      (tr-plan-tour "x" (ignore) :name name))
    (should (gethash "FromLexical" tr--tours))))

(ert-deftest tr-plan-tour-nests-an-eager-subtour-as-data ()
  (tr-test-with-tours
    (let ((name "Sub"))
      (tr-plan-tour "outer" (ignore)
                    "take-sub" (tr-plan-tour "inner" (ignore) :name name)
                    :name "Outer")
      (should (tr--tour-p (gethash "Sub" tr--tours)))
      (let ((form (plist-get (nth 1 (tr--stops "Outer")) :form)))
        (should (eq (car form) 'quote))
        (should (tr--tour-p (cadr form)))
        (should (equal (plist-get (cadr form) :name) "Sub"))))))

(ert-deftest tr-plan-tour-stores-a-tour-level-error-policy ()
  (tr-test-with-tours
    (tr-plan-tour "x" (ignore) :on-error 'skip :name "T")
    (should (eq (plist-get (gethash "T" tr--tours) :on-error) 'skip))))

(ert-deftest tr-plan-tour-evaluates-a-label-form-at-plan-time ()
  (tr-test-with-tours
    (let ((label (format "stop-%d" 1)))
      (tr-plan-tour label (ignore) :name "T"))
    (should (equal (plist-get (car (tr--stops "T")) :label) "stop-1"))))

(ert-deftest tr-stop-builds-a-plist ()
  (let ((stop (tr-stop "Visit" (tr-visit-buffer "x") :on-error 'skip)))
    (should (equal (plist-get stop :label) "Visit"))
    (should (equal (plist-get stop :form) '(tr-visit-buffer "x")))
    (should (eq (plist-get stop :on-error) 'skip))))

;;;; Splitting args into stops

(ert-deftest tr-split-stops-pairs-labels-with-forms ()
  (should (equal (tr--split-stops '("a" (foo) "b" (bar) :name "T"))
                 '((("a" (foo)) ("b" (bar))) :name "T"))))

(ert-deftest tr-split-stops-on-only-keywords ()
  (should (equal (tr--split-stops '(:name "T")) '(nil :name "T"))))

(ert-deftest tr-split-stops-errors-when-a-label-is-missing ()
  (should-error (tr--split-stops '("a" (ignore) (tr-plan-tour "x" (ignore))
                                  :name "A"))
                :type 'user-error))

(ert-deftest tr-split-stops-errors-when-a-form-is-missing ()
  (should-error (tr--split-stops '("a" (ignore) "dangling" :name "A"))
                :type 'user-error)
  (should-error (tr--split-stops '("a")) :type 'user-error))

(ert-deftest tr-eager-p-only-matches-a-bare-plan-tour ()
  (should (tr--eager-p '(tr-plan-tour "x" (ignore))))
  (should-not (tr--eager-p '(progn (tr-plan-tour "x" (ignore)))))
  (should-not (tr--eager-p 'tr-plan-tour))
  (should-not (tr--eager-p "str"))
  (should-not (tr--eager-p nil)))

(ert-deftest tr-stop-form-quotes-plain-forms ()
  (should (equal (tr--stop-form '("L" (ignore)))
                 '(list :label "L" :form (quote (ignore))))))

(ert-deftest tr-stop-form-leaves-a-nested-plan-tour-as-data ()
  (should (equal (tr--stop-form '("L" (tr-plan-tour "x" (ignore))))
                 '(list :label "L"
                        :form (list 'quote (tr-plan-tour "x" (ignore)))))))

(ert-deftest tr-stop-form-rejects-a-malformed-pair ()
  (should-error (tr--stop-form '("L")) :type 'user-error)
  (should-error (tr--stop-form '("L" a b)) :type 'user-error)
  (should-error (tr--stop-form nil) :type 'user-error)
  (should-error (tr--stop-form "L") :type 'user-error))

;;;; Helpers

(ert-deftest tr-list-helpers ()
  (should (equal (tr--list-delete '(1 2 3) 1) '(1 3)))
  (should (equal (tr--list-delete '(1 2 3) 0) '(2 3)))
  (should (equal (tr--list-move '(1 2 3) 0 2) '(2 3 1)))
  (should (equal (tr--list-move '(1 2 3) 2 0) '(3 1 2)))
  (should (equal (tr--insert-at '(1 2 3) 1 'x) '(1 x 2 3)))
  (should (equal (tr--insert-at () 0 'x) '(x)))
  (should (equal (tr--insert-at '(1 2 3) 99 'x) '(1 2 3 x))))

(ert-deftest tr-start-index-understands-numbers-and-labels ()
  (tr-test-with-tours
    (tr-plan-tour "one" (ignore) "two" (ignore) "three" (ignore) :name "T")
    (should (= 0 (tr--start-index "T" nil)))
    (should (= 0 (tr--start-index "T" 1)))
    (should (= 2 (tr--start-index "T" 3)))
    (should (= 2 (tr--start-index "T" 99)))
    (should (= 1 (tr--start-index "T" "two")))
    (should (= 0 (tr--start-index "T" "missing")))))

;;;; Running stops

(ert-deftest tr-run-stop-honours-a-skip-policy ()
  (let ((stop (list :label "boom" :form '(error "bang") :on-error 'skip)))
    (should (null (tr--run-stop stop)))))

(ert-deftest tr-run-stop-honours-an-abort-policy ()
  (let ((stop (list :label "boom" :form '(error "bang") :on-error 'abort)))
    (should-error (tr--run-stop stop) :type 'error)))

(ert-deftest tr-run-stop-falls-back-to-the-tour-policy ()
  (tr-test-with-tours
    (tr-plan-tour "boom" (error "bang")
                  "fine" (setq tr-test-log (cons 'fine tr-test-log))
                  :on-error 'skip
                  :name "E")
    (tr-begin-tour "E")
    (tr-next-stop)
    (should (equal tr-test-log '(fine)))))

(ert-deftest tr-run-stop-falls-back-to-the-user-option ()
  (tr-test-with-tours
    (setq tr-error-policy 'skip)
    (tr-plan-tour "boom" (error "bang")
                  "fine" (setq tr-test-log (cons 'fine tr-test-log))
                  :name "E")
    (tr-begin-tour "E")
    (tr-next-stop)
    (should (equal tr-test-log '(fine)))))

(ert-deftest tr-error-policy-stop-wins-over-tour-and-option ()
  (tr-test-with-tours
    (let ((tr-error-policy 'abort)
          (stop (list :label "s" :form '(ignore) :on-error 'skip)))
      (should (eq (tr--error-policy stop) 'skip)))))

(ert-deftest tr-error-policy-falls-back-to-tour-then-option ()
  (tr-test-with-tours
    (tr-plan-tour "x" (ignore) :on-error 'skip :name "T")
    (tr-begin-tour "T")
    (should (eq (tr--error-policy (list :label "s" :form '(ignore))) 'skip))))

(ert-deftest tr-error-policy-falls-back-to-the-user-option ()
  (tr-test-with-tours
    (setq tr-error-policy 'skip)
    (should (eq (tr--error-policy (list :label "s" :form '(ignore))) 'skip))))

(ert-deftest tr-error-choice-reads-ask-and-honours-the-answer ()
  (let ((tr--stack nil)
        (tr-error-policy 'ask)
        (stop (list :label "s" :form '(ignore))))
    (dolist (pair '((?s . skip) (?r . retry) (?a . abort)))
      (tr-test-with-stub read-multiple-choice
          (lambda (&rest _) (list (car pair)))
        (should (eq (tr--error-choice stop '(error "x")) (cdr pair)))))))

;;;; Beginning and ending

(ert-deftest tr-begin-tour-runs-the-first-stop ()
  (tr-test-with-tours
    (tr-test-build-nested)
    (tr-begin-tour "A")
    (should (equal tr-test-log '(a0)))
    (should (equal (mapcar #'car tr--stack) '("A")))
    (should (= 0 (cdr (car tr--stack))))))

(ert-deftest tr-begin-tour-starts-at-a-label ()
  (tr-test-with-tours
    (tr-test-build-nested)
    (tr-begin-tour "A" "take-b")
    (should (equal tr-test-log '(b0)))
    (should (equal (mapcar #'car tr--stack) '("B" "A")))))

(ert-deftest tr-begin-tour-follows-an-explicit-path ()
  (tr-test-with-tours
    (tr-test-build-nested)
    (tr-begin-tour "A" 1 '("B" . 1))
    (should (equal (mapcar #'car tr--stack) '("B" "A")))
    (should (= 1 (cdr (car tr--stack))))
    (should (equal tr-test-log '(b1)))))

(ert-deftest tr-begin-tour-rejects-an-unknown-tour ()
  (tr-test-with-tours
    (should-error (tr-begin-tour "nope") :type 'user-error)))

(ert-deftest tr-end-tour-returns-to-the-origin ()
  (tr-test-with-tours
    (let ((origin (current-buffer)))
      (unwind-protect
          (progn
            (tr-plan-tour "go" (switch-to-buffer
                                (get-buffer-create " *tr-other*"))
                          :name "T")
            (tr-begin-tour "T")
            (should (equal (buffer-name) " *tr-other*"))
            (tr-end-tour)
            (should (eq (current-buffer) origin)))
        (switch-to-buffer origin)
        (let ((buf (get-buffer " *tr-other*")))
          (when buf (kill-buffer buf)))))))

;;;; Navigation

(ert-deftest tr-next-stop-walks-into-and-out-of-a-subtour ()
  (tr-test-with-tours
    (tr-test-build-nested)
    (tr-begin-tour "A")
    (tr-next-stop)
    (should (equal tr-test-log '(b0 a0)))
    (should (equal (mapcar #'car tr--stack) '("B" "A")))
    (tr-next-stop)
    (should (equal tr-test-log '(b1 b0 a0)))
    (should (equal (mapcar #'car tr--stack) '("B" "A")))
    (tr-next-stop)
    (should (equal tr-test-log '(a2 b1 b0 a0)))
    (should (equal (mapcar #'car tr--stack) '("A")))))

(ert-deftest tr-next-stop-ends-the-tour-past-the-last-stop ()
  (tr-test-with-tours
    (tr-plan-tour "only" (ignore) :name "Solo")
    (tr-begin-tour "Solo")
    (tr-next-stop)
    (should (null tr--stack))
    (should (null tr--current-tour))))

(ert-deftest tr-prev-stop-within-a-subtour ()
  (tr-test-with-tours
    (tr-test-build-nested)
    (tr-begin-tour "A" 2)               ; spawning stop, entering B at b0
    (tr-next-stop)                      ; b1
    (tr-prev-stop)                      ; back to b0
    (should (equal (mapcar #'car tr--stack) '("B" "A")))
    (should (= 0 (cdr (car tr--stack))))))

(ert-deftest tr-prev-stop-at-the-first-stop-of-a-tour-only-complains ()
  (tr-test-with-tours
    (tr-plan-tour "only" (ignore) :name "Solo")
    (tr-begin-tour "Solo")
    (tr-prev-stop)
    (should (equal (mapcar #'car tr--stack) '("Solo")))
    (should (= 0 (cdr (car tr--stack))))))

(ert-deftest tr-prev-stop-rewinds-into-a-subtour ()
  "Backing into a sub-tour should land on its deepest last stop."
  (tr-test-with-tours
    (tr-test-build-nested)
    (tr-begin-tour "A" 3)               ; a2
    (tr-prev-stop)
    (should (equal (mapcar #'car tr--stack) '("B" "A")))
    (should (= 1 (cdr (car tr--stack))))))

(ert-deftest tr-prev-stop-leaves-a-subtour-for-the-preceding-parent-stop ()
  "From a sub-tour's first stop, back should land on the stop before the spawner."
  (tr-test-with-tours
    (tr-test-build-nested)
    (tr-begin-tour "A" 2)               ; spawning stop, entering B at b0
    (tr-prev-stop)
    (should (equal (mapcar #'car tr--stack) '("A")))
    (should (= 0 (cdr (car tr--stack))))))

(ert-deftest tr-prev-stop-does-not-re-run-the-stop-it-lands-on ()
  "Rewinding must not turn a plain previous stop into the tour's last stop."
  (tr-test-with-tours
    (tr-plan-tour "s0" (setq tr-test-log (cons 's0 tr-test-log))
                  "s1" (setq tr-test-log (cons 's1 tr-test-log))
                  "s2" (setq tr-test-log (cons 's2 tr-test-log))
                  :name "Plain")
    (tr-begin-tour "Plain" 3)
    (setq tr-test-log nil)
    (tr-prev-stop)
    (should (equal tr-test-log '(s1)))
    (should (= 1 (cdr (car tr--stack))))))

;;;; Tour menu

(ert-deftest tr-menu-root-is-flat-without-a-menu ()
  (tr-test-with-tours
    (let ((tr-tour-menu nil))
      (tr-plan-tour "x" (ignore) :name "Beta")
      (tr-plan-tour "x" (ignore) :name "Alpha")
      (should (equal (tr--menu-root) '("Alpha" "Beta"))))))

(ert-deftest tr-menu-root-honours-groups-and-lists-the-rest ()
  (tr-test-with-tours
    (let ((tr-tour-menu '(("Demos" "Beta")))
          (tr-menu-show-unlisted t))
      (tr-plan-tour "x" (ignore) :name "Alpha")
      (tr-plan-tour "x" (ignore) :name "Beta")
      (let ((root (tr--menu-root)))
        (should (equal (car root) '("Demos" "Beta")))
        (should (equal (cdr root) '(("Other tours" "Alpha"))))))))

(ert-deftest tr-menu-root-drops-unlisted-tours-when-asked ()
  (tr-test-with-tours
    (let ((tr-tour-menu '(("Demos" "Beta")))
          (tr-menu-show-unlisted nil))
      (tr-plan-tour "x" (ignore) :name "Alpha")
      (tr-plan-tour "x" (ignore) :name "Beta")
      (should (equal (tr--menu-root) '(("Demos" "Beta")))))))

(ert-deftest tr-menu-entries-separate-groups-from-tours ()
  (tr-test-with-tours
    (tr-plan-tour "x" (ignore) :name "T")
    (should (equal (tr--menu-entries '("T" ("G" "T")))
                   '(("T" tour . "T") ("G/" group "T"))))))

(ert-deftest tr-tour-annotation-counts-stops ()
  (tr-test-with-tours
    (tr-plan-tour "x" (ignore) "y" (ignore) :name "T")
    (should (string-match-p "2 stops" (tr--tour-annotation "T")))
    (should (string-match-p "undefined" (tr--tour-annotation "gone")))))

(ert-deftest tr-menu-read-offers-up-only-when-nested ()
  (let (seen)
    (tr-test-with-stub completing-read
        (lambda (_prompt collection &rest _)
          (setq seen (all-completions "" collection))
          "T")
      (tr--menu-read '(("T"))))
    (should-not (member ".." seen)))
  (let (seen)
    (tr-test-with-stub completing-read
        (lambda (_prompt collection &rest _)
          (setq seen (all-completions "" collection))
          "T")
      (tr--menu-read '(("T") ("T"))))
    (should (member ".." seen))))

(ert-deftest tr-pick-tour-walks-into-a-group-and-picks ()
  (tr-test-with-tours
    (let ((tr-tour-menu '(("Demos" "Beta"))))
      (tr-plan-tour "x" (ignore) :name "Beta")
      (tr-test-with-stub completing-read
          (tr-test-answers "Demos/" "Beta")
        (should (equal (tr-pick-tour) "Beta"))))))

(ert-deftest tr-pick-tour-returns-nil-going-up-from-the-root ()
  (tr-test-with-tours
    (let ((tr-tour-menu '(("Demos" "Alpha"))))
      (tr-plan-tour "x" (ignore) :name "Alpha")
      (tr-test-with-stub completing-read
          (tr-test-answers "Demos/" ".." "..")
        (should (null (tr-pick-tour)))))))

(ert-deftest tr-pick-tour-signals-without-tours ()
  (tr-test-with-tours
    (should-error (tr-pick-tour) :type 'user-error)))

(ert-deftest tr-listed-walks-groups-recursively ()
  (should (equal (sort (tr--listed '("a" ("g" "b" ("h" "c")))) #'string<)
                 '("a" "b" "c"))))

;;;; Stop picking

(ert-deftest tr-pick-stop-runs-the-picked-stop ()
  (tr-test-with-tours
    (tr-plan-tour "first" (setq tr-test-log (cons 'first tr-test-log))
                  "second" (setq tr-test-log (cons 'second tr-test-log))
                  :name "T")
    (tr-begin-tour "T")
    (setq tr-test-log nil)
    (tr-test-with-stub completing-read
        (lambda (&rest _) "second")
      (tr-pick-stop))
    (should (equal tr-test-log '(second)))
    (should (= 1 (cdr (car tr--stack))))))

(ert-deftest tr-pick-stop-up-at-the-root-ends-the-tour ()
  (tr-test-with-tours
    (tr-plan-tour "only" (ignore) :name "T")
    (tr-begin-tour "T")
    (tr-test-with-stub completing-read
        (lambda (&rest _) ".. (end tour)")
      (tr-pick-stop))
    (should (null tr--stack))))

(ert-deftest tr-pick-stop-up-in-a-subtour-goes-to-the-parent ()
  (tr-test-with-tours
    (tr-plan-tour "a0" (ignore)
                  "take-b" (tr-plan-tour "b0" (ignore) :name "B")
                  :name "A")
    (tr-begin-tour "A" 2)
    (tr-test-with-stub completing-read
        (lambda (&rest _) ".. (up to A)")
      (tr-pick-stop))
    (should (equal (mapcar #'car tr--stack) '("A")))))

;;;; Back tour and current-tour tracking

(ert-deftest tr-back-tour-signals-at-the-outermost-level ()
  (tr-test-with-tours
    (tr-plan-tour "s0" (ignore) :name "T")
    (tr-begin-tour "T")
    (should-error (tr-back-tour) :type 'user-error)))

(ert-deftest tr-back-tour-pops-to-the-parent-and-runs ()
  (tr-test-with-tours
    (tr-plan-tour "a0" (setq tr-test-log (cons 'a0 tr-test-log))
                  "take-b" (tr-plan-tour "b0" (ignore) :name "B")
                  :name "A")
    (tr-begin-tour "A" "take-b")
    (setq tr-test-log nil)
    (tr-test-with-stub completing-read
        (lambda (&rest _) "a0")
      (tr-back-tour))
    (should (equal (mapcar #'car tr--stack) '("A")))
    (should (equal tr-test-log '(a0)))))

(ert-deftest tr-descending-updates-current-tour-and-so-does-coming-back ()
  (tr-test-with-tours
    (tr-test-build-nested)
    (tr-begin-tour "A" 2)
    (should (equal tr--current-tour "B"))
    (tr-next-stop)                      ; b1
    (should (equal tr--current-tour "B"))
    (tr-next-stop)                      ; resumes A at a2
    (should (equal tr--current-tour "A"))))

;;;; Editing a tour

(ert-deftest tr-edit-tour-fills-a-buffer-with-the-plist ()
  (tr-test-with-tours
    (tr-plan-tour "only" (ignore) :name "T")
    (unwind-protect
        (progn
          (tr-edit-tour "T")
          (should (equal (buffer-name) "*tour: T*"))
          (should (equal tr--edit-tour-name "T"))
          (goto-char (point-min))
          (let ((read-back (read (current-buffer))))
            (should (tr--tour-p read-back))
            (should (equal (plist-get read-back :name) "T"))))
      (when (get-buffer "*tour: T*") (kill-buffer "*tour: T*")))))

(ert-deftest tr-commit-tour-registers-the-edited-plist ()
  (tr-test-with-tours
    (tr-plan-tour "only" (ignore) :name "T")
    (unwind-protect
        (progn
          (tr-edit-tour "T")
          (erase-buffer)
          (insert "(:name \"T\" :stops ((:label \"new\" :form (ignore))))")
          (tr-commit-tour)
          (should (equal (plist-get (car (tr--stops "T")) :label) "new")))
      (when (get-buffer "*tour: T*") (kill-buffer "*tour: T*")))))

(ert-deftest tr-commit-tour-errors-outside-an-editor ()
  (should-error (tr-commit-tour) :type 'user-error))

;;;; Editing the registry

(ert-deftest tr-add-tour-appends-a-stop ()
  (tr-test-with-tours
    (tr-plan-tour "a0" (ignore) :name "T")
    (tr-add-tour "a1" '(ignore) "T")
    (should (= 2 (length (tr--stops "T"))))
    (should (equal (plist-get (nth 1 (tr--stops "T")) :label) "a1"))))

(ert-deftest tr-add-tour-creates-a-tour-when-missing ()
  (tr-test-with-tours
    (tr-add-tour "first" '(ignore) "NewTour")
    (should (= 1 (length (tr--stops "NewTour"))))
    (should (equal (plist-get (gethash "NewTour" tr--tours) :name)
                   "NewTour"))))

(ert-deftest tr-add-tour-appends-to-current-tour-when-name-omitted ()
  (tr-test-with-tours
    (tr-plan-tour "a0" (ignore) :name "T")
    (tr-begin-tour "T")
    (tr-add-tour "a1" '(ignore))
    (should (= 2 (length (tr--stops "T"))))))

(ert-deftest tr-nest-tour-inserts-a-nesting-stop ()
  (tr-test-with-tours
    (tr-plan-tour "a0" (ignore) :name "P")
    (tr-plan-tour "b0" (ignore) :name "C")
    (tr-nest-tour "P" "C")
    (let ((stop (nth 1 (tr--stops "P"))))
      (should (equal (plist-get stop :label) "C"))
      (should (tr--stop-nests-p stop "C")))))

(ert-deftest tr-nest-tour-at-an-index ()
  (tr-test-with-tours
    (tr-plan-tour "a0" (ignore) "a1" (ignore) :name "P")
    (tr-plan-tour "b0" (ignore) :name "C")
    (tr-nest-tour "P" "C" 1)
    (should (equal (mapcar (lambda (s) (plist-get s :label))
                           (tr--stops "P"))
                   '("a0" "C" "a1")))))

(ert-deftest tr-raise-tour-inlines-the-nested-stops ()
  (tr-test-with-tours
    (tr-plan-tour "b0" (ignore) :name "B")
    (tr-plan-tour "a0" (ignore)
                  "take-b" (tr-plan-tour "b0" (ignore) :name "B")
                  :name "A")
    (tr-raise-tour "B")
    (let ((stops (tr--stops "A")))
      (should (= 2 (length stops)))
      (should (equal (plist-get (nth 0 stops) :label) "a0"))
      (should (equal (plist-get (nth 1 stops) :label) "b0")))))

(ert-deftest tr-raise-tour-complains-when-nothing-nests-it ()
  (tr-test-with-tours
    (tr-plan-tour "a0" (ignore) :name "A")
    (should-error (tr-raise-tour "A") :type 'user-error)))

(ert-deftest tr-remove-tour-drops-the-registration ()
  (tr-test-with-tours
    (let ((tr-tour-directory (make-temp-file "touring-test" t)))
      (unwind-protect
          (progn
            (tr-plan-tour "x" (ignore) :name "Gone")
            (tr-remove-tour "Gone")     ; nothing saved, so no question asked
            (should-not (gethash "Gone" tr--tours)))
        (delete-directory tr-tour-directory t)))))

;;;; Persistence

(ert-deftest tr-tour-file-sanitises-the-name ()
  (let ((tr-tour-directory "/tmp/touring/"))
    (should (equal (file-name-nondirectory (tr--tour-file "Demo/One"))
                   "Demo_One.eld"))))

(ert-deftest tr-save-and-load-round-trip ()
  (tr-test-with-tours
    (let ((tr-tour-directory (make-temp-file "touring-test" t)))
      (unwind-protect
          (progn
            (tr-plan-tour "one" (ignore) "two" (message "hi") :name "Saved")
            (tr-save-tour "Saved")
            (should (file-exists-p (tr--tour-file "Saved")))
            (setq tr--tours (make-hash-table :test #'equal))
            (tr-load-tours)
            (should (tr--tour-p (gethash "Saved" tr--tours)))
            (should (equal (nth 0 (tr--stops "Saved"))
                           '(:label "one" :form (ignore))))
            (should (equal (nth 1 (tr--stops "Saved"))
                           '(:label "two" :form (message "hi")))))
        (delete-directory tr-tour-directory t)))))

(ert-deftest tr-write-tour-to-an-explicit-file ()
  (tr-test-with-tours
    (let ((file (make-temp-file "tr-tour" nil ".eld")))
      (unwind-protect
          (progn
            (tr-plan-tour "x" (ignore) :name "W")
            (tr-write-tour (gethash "W" tr--tours) file)
            (should (file-exists-p file))
            (with-temp-buffer
              (insert-file-contents file)
              (goto-char (point-min))
              (search-forward "\n")     ; skip the modeline comment
              (let ((tour (read (current-buffer))))
                (should (tr--tour-p tour))
                (should (equal (plist-get tour :name) "W")))))
        (when (file-exists-p file) (delete-file file))))))

;;;; Buffer tours

(ert-deftest tr-buffer-tour-builds-visit-stops ()
  (tr-test-with-tours
    (tr-create-buffer-tour "Files" '("/tmp/a.el" ("/tmp/b.el" . 42)))
    (let ((stops (tr--stops "Files")))
      (should (equal (mapcar (lambda (s) (plist-get s :label)) stops)
                     '("a.el" "b.el @42")))
      (should (equal (plist-get (nth 0 stops) :form)
                     '(tr-visit-buffer (quote "/tmp/a.el"))))
      (should (equal (plist-get (nth 1 stops) :form)
                     '(tr-visit-buffer (quote ("/tmp/b.el" . 42))))))))

(ert-deftest tr-buffer-tour-accepts-live-buffers ()
  (tr-test-with-tours
    (let ((buf (get-buffer-create " *tr-test-tour-buf*")))
      (unwind-protect
          (progn
            (tr-create-buffer-tour "Live" (list buf))
            (should (equal (plist-get (car (tr--stops "Live")) :label)
                           " *tr-test-tour-buf*"))
            (should (equal (plist-get (car (tr--stops "Live")) :form)
                           (list 'tr-visit-buffer (list 'quote buf)))))
        (kill-buffer buf)))))

(ert-deftest tr-visit-buffer-visits-a-file-and-moves-point ()
  (let ((file (make-temp-file "touring" nil ".txt"))
        (origin (current-buffer)))
    (unwind-protect
        (progn
          (with-temp-file file (insert "hello world\n"))
          (tr-visit-buffer (cons file 3))
          (should (equal (file-truename (buffer-file-name))
                         (file-truename file)))
          (should (= 3 (point))))
      (let ((buf (get-file-buffer file)))
        (when buf (kill-buffer buf)))
      (switch-to-buffer origin)
      (delete-file file))))

;;;; Buffer list editor (unit level)

(ert-deftest tr-buffer-list-render-lists-specs-and-marks-the-current ()
  (with-temp-buffer
    (tr-buffer-list-mode)
    (setq tr--edit-specs '("/tmp/a.el" ("/tmp/b.el" . 42))
          tr--edit-index 1)
    (tr--buffer-list-render)
    (should (string-match-p "a\\.el" (buffer-string)))
    (should (string-match-p "b\\.el @42" (buffer-string)))
    (should (string-match-p "^> " (buffer-string)))))

(ert-deftest tr-buffer-list-delete-removes-and-clamps ()
  (with-temp-buffer
    (tr-buffer-list-mode)
    (setq tr--edit-specs '("a" "b" "c") tr--edit-index 1)
    (tr-buffer-list-delete)
    (should (equal tr--edit-specs '("a" "c")))
    (should (= tr--edit-index 1))))

(ert-deftest tr-buffer-list-next-and-prev-clamp ()
  (with-temp-buffer
    (tr-buffer-list-mode)
    (setq tr--edit-specs '("a" "b") tr--edit-index 0)
    (tr-buffer-list-prev)
    (should (= tr--edit-index 0))
    (tr-buffer-list-next)
    (should (= tr--edit-index 1))
    (tr-buffer-list-next)
    (should (= tr--edit-index 1))))

(ert-deftest tr-buffer-list-move-up-and-down ()
  (with-temp-buffer
    (tr-buffer-list-mode)
    (setq tr--edit-specs '("a" "b" "c") tr--edit-index 1)
    (tr-buffer-list-move-up)
    (should (equal tr--edit-specs '("b" "a" "c")))
    (should (= tr--edit-index 0))
    (tr-buffer-list-move-down)
    (should (equal tr--edit-specs '("a" "b" "c")))
    (should (= tr--edit-index 1))))

(ert-deftest tr-buffer-list-add-buffer-appends-the-choice ()
  (with-temp-buffer
    (tr-buffer-list-mode)
    (tr-test-with-stub completing-read
        (lambda (&rest _) "*scratch*")
      (tr-buffer-list-add-buffer))
    (should (equal tr--edit-specs '("*scratch*")))
    (should (= tr--edit-index 0))))

(ert-deftest tr-buffer-list-finish-accepts-and-exits ()
  (with-temp-buffer
    (tr-buffer-list-mode)
    (setq tr--edit-specs '("a" "b"))
    (tr-test-with-stub exit-recursive-edit
        (lambda (&rest _) nil)
      (tr-buffer-list-finish))
    (should tr--edit-done)
    (should (equal tr--edit-result '("a" "b")))))

(ert-deftest tr-buffer-list-abort-leaves-result-nil ()
  (with-temp-buffer
    (tr-buffer-list-mode)
    (setq tr--edit-specs '("a"))
    (tr-test-with-stub exit-recursive-edit
        (lambda (&rest _) nil)
      (tr-buffer-list-abort))
    (should-not tr--edit-done)
    (should (null tr--edit-result))))

(ert-deftest tr-buffer-list-mode-is-derived-from-special-mode ()
  (with-temp-buffer
    (tr-buffer-list-mode)
    (should (derived-mode-p 'special-mode))))

(ert-deftest tr-buffer-list-mode-map-has-the-documented-keys ()
  (should (eq (lookup-key tr-buffer-list-mode-map "a")
              #'tr-buffer-list-add-buffer))
  (should (eq (lookup-key tr-buffer-list-mode-map "f")
              #'tr-buffer-list-add-file))
  (should (eq (lookup-key tr-buffer-list-mode-map "d")
              #'tr-buffer-list-delete))
  (should (eq (lookup-key tr-buffer-list-mode-map (kbd "RET"))
              #'tr-buffer-list-finish))
  (should (eq (lookup-key tr-buffer-list-mode-map "q")
              #'tr-buffer-list-abort)))

;;;; Previews

(ert-deftest tr-preview-target-finds-a-live-buffer ()
  (let ((buf (get-buffer-create " *tr-test-live*")))
    (unwind-protect
        (let* ((stop (list :label "b"
                           :form (list 'tr-visit-buffer
                                       (list 'quote " *tr-test-live*"))))
               (target (tr--preview-target stop)))
          (should (consp target))
          (should (eq (car target) buf))
          (should (= 1 (cdr target))))
      (kill-buffer buf))))

(ert-deftest tr-preview-target-falls-back-to-the-form ()
  (let ((target (tr--preview-target (list :label "x" :form '(message "hi")))))
    (should (stringp target))
    (should (string-match-p "Will run" target))
    (should (string-match-p "message" target))))

(ert-deftest tr-preview-target-uses-a-supplied-function ()
  (let* ((stop (list :label "x" :form '(ignore)
                     :preview (lambda (_stop) "custom preview")))
         (target (tr--preview-target stop)))
    (should (equal target "custom preview"))))

(ert-deftest tr-preview-target-shows-a-compound-form ()
  "The fallback must fire for a form that is not visit-shaped."
  (let ((target (tr--preview-target
                 (list :label "x"
                       :form '(progn (find-file "x") (goto-char 3))))))
    (should (stringp target))
    (should (string-match-p "Will run" target))
    (should (string-match-p "progn" target))))

(ert-deftest tr-preview-spec-target-returns-a-live-buffer ()
  (let ((buf (get-buffer-create " *tr-test-live*")))
    (unwind-protect
        (let ((target (tr--preview-spec-target " *tr-test-live*")))
          (should (consp target))
          (should (eq (car target) buf))
          (should (= 1 (cdr target))))
      (kill-buffer buf))))

(ert-deftest tr-preview-spec-target-uses-a-cons-position ()
  (let ((buf (get-buffer-create " *tr-test-live*")))
    (unwind-protect
        (let ((target (tr--preview-spec-target (cons " *tr-test-live*" 42))))
          (should (eq (car target) buf))
          (should (= 42 (cdr target))))
      (kill-buffer buf))))

(ert-deftest tr-preview-spec-target-explains-an-unknown-buffer ()
  (let ((target (tr--preview-spec-target "/nonexistent/touring/xyz")))
    (should (stringp target))
    (should (string-match-p "not visited" target))))

(ert-deftest tr-form-preview-truncates-long-forms ()
  (should (equal (tr--form-preview '(ignore)) "(ignore)"))
  (let ((long (tr--form-preview (make-list 100 'x))))
    (should (<= (length long) 48))
    (should (string-suffix-p "..." long))))

(defvar tr-test-messages nil
  "Messages captured by `tr-test-capture-messages'.")

(defmacro tr-test-capture-messages (&rest body)
  "Return the messages BODY emits, as a list of strings."
  (declare (indent 0))
  `(let ((tr-test-messages nil))
     (tr-test-with-stub message
         (lambda (fmt &rest args)
           (push (apply #'format-message fmt args) tr-test-messages))
       ,@body)
     (nreverse tr-test-messages)))

(defun tr-test-messages-mentioning (needle messages)
  "Return the elements of MESSAGES that contain NEEDLE."
  (let (out)
    (dolist (m messages (nreverse out))
      (when (string-match-p needle m) (push m out)))))

;;;; Announcing the end of a tour

(ert-deftest tr-next-stop-announces-the-end-at-the-outermost-level ()
  (tr-test-with-tours
    (tr-plan-tour "only" (ignore) :name "Solo")
    (tr-begin-tour "Solo")
    (let ((messages (tr-test-capture-messages (tr-next-stop))))
      (should (equal messages '("Tour Solo finished")))
      (should (null tr--stack))
      (should (null tr--current-tour)))))

(ert-deftest tr-next-stop-names-the-outermost-tour-from-a-subtour ()
  "Overshooting the end from inside B must announce A, not B."
  (tr-test-with-tours
    (tr-test-build-nested)
    (tr-begin-tour "A" 2)               ; spawning stop, entering B at b0
    (tr-next-stop)                      ; b1
    (tr-next-stop)                      ; resumes A at a2
    (should (equal (mapcar #'car tr--stack) '("A")))
    (let ((messages (tr-test-capture-messages (tr-next-stop))))
      (should (equal messages '("Tour A finished")))
      (should (null tr--stack)))))

(ert-deftest tr-next-stop-is-silent-when-a-subtour-completes ()
  "Running off the end of B resumes A; that is not the end of a tour."
  (tr-test-with-tours
    (tr-test-build-nested)
    (tr-begin-tour "A" 2)               ; entering B at b0
    (let ((messages (tr-test-capture-messages (tr-next-stop))))
      (should (null messages))
      (should (equal (mapcar #'car tr--stack) '("B" "A")))
      (should (= 1 (cdr (car tr--stack)))))))

(ert-deftest tr-next-stop-signals-when-no-tour-is-in-progress ()
  (tr-test-with-tours
    (should-error (tr-next-stop) :type 'user-error)))

(ert-deftest tr-end-tour-does-not-announce ()
  "Ending by command is deliberate; only pressing forward announces."
  (tr-test-with-tours
    (tr-plan-tour "only" (ignore) :name "T")
    (tr-begin-tour "T")
    (let ((messages (tr-test-capture-messages (tr-end-tour))))
      (should (null (tr-test-messages-mentioning "finished" messages)))
      (should (null tr--stack)))))

(ert-deftest tr-end-tour-survives-a-killed-origin ()
  "A dead origin must not leave the tour un-endable."
  (tr-test-with-tours
    (let ((dead (generate-new-buffer " *tr-dead*")))
      (kill-buffer dead)
      (tr-plan-tour "only" (ignore) :name "T")
      (tr-begin-tour "T")
      (setq tr--origin (list dead 1))   ; pretend it died mid-tour
      (let ((messages (tr-test-capture-messages (tr-end-tour))))
        (should (tr-test-messages-mentioning "gone" messages))
        (should (null tr--stack))
        (should (null tr--current-tour))
        (should (null tr--origin))))))

(ert-deftest tr-pick-stop-hides-the-end-entry-when-asked ()
  (tr-test-with-tours
    (let ((tr-pick-stop-show-end nil))
      (tr-plan-tour "only" (ignore) :name "T")
      (tr-begin-tour "T")
      (let (seen)
        (tr-test-with-stub completing-read
            (lambda (_prompt collection &rest _)
              (setq seen (all-completions "" collection))
              "only")
          (tr-pick-stop))
        (should-not (member ".. (end tour)" seen))))))

(ert-deftest tr-pick-stop-keeps-the-up-entry-when-nested ()
  (tr-test-with-tours
    (let ((tr-pick-stop-show-end nil))
      (tr-plan-tour "a0" (ignore)
                    "take-b" (tr-plan-tour "b0" (ignore) :name "B")
                    :name "A")
      (tr-begin-tour "A" 2)
      (let (seen)
        (tr-test-with-stub completing-read
            (lambda (_prompt collection &rest _)
              (setq seen (all-completions "" collection))
              "b0")
          (tr-pick-stop))
        (should (member ".. (up to A)" seen))))))

(ert-deftest tr-begin-tour-opens-the-menu-when-asked ()
  (tr-test-with-tours
    (let ((tr-begin-in-menu t))
      (tr-plan-tour "first" (setq tr-test-log (cons 'first tr-test-log))
                    "second" (setq tr-test-log (cons 'second tr-test-log))
                    :name "T")
      (tr-test-with-stub completing-read
          (lambda (&rest _) "second")
        (tr-begin-tour "T"))
      (should (equal tr-test-log '(second)))
      (should (= 1 (cdr (car tr--stack)))))))

(ert-deftest tr-begin-tour-skips-the-menu-for-an-explicit-start ()
  (tr-test-with-tours
    (let ((tr-begin-in-menu t))
      (tr-plan-tour "first" (setq tr-test-log (cons 'first tr-test-log))
                    "second" (setq tr-test-log (cons 'second tr-test-log))
                    :name "T")
      (tr-begin-tour "T" 2)
      (should (equal tr-test-log '(second))))))

(ert-deftest tr-begin-tour-honours-a-per-tour-menu-key ()
  (tr-test-with-tours
    (let ((tr-begin-in-menu nil))
      (tr--register-tour (list :name "M" :menu t
                               :stops (list (list :label "s0"
                                                  :form '(setq tr-test-log
                                                               (cons 's0 tr-test-log))))))
      (tr-test-with-stub completing-read
          (lambda (&rest _) "s0")
        (tr-begin-tour "M"))
      (should (equal tr-test-log '(s0))))))

(ert-deftest tr-buffer-tour-marks-its-tours-for-a-menu ()
  (tr-test-with-tours
    (let ((tr-buffer-tour-menus t))
      (tr-create-buffer-tour "Files" '("/tmp/a.el"))
      (should (plist-get (gethash "Files" tr--tours) :menu)))
    (let ((tr-buffer-tour-menus nil))
      (tr-create-buffer-tour "Files" '("/tmp/a.el"))
      (should-not (plist-member (gethash "Files" tr--tours) :menu)))))

(ert-deftest tr-pick-stop-hides-end-for-a-tour-that-asks ()
  (tr-test-with-tours
    (tr--register-tour
     (list :name "Q" :end nil
           :stops (list (list :label "q0"
                              :form '(setq tr-test-log (cons 'q0 tr-test-log))))))
    (tr-begin-tour "Q" "q0")
    (let (seen)
      (tr-test-with-stub completing-read
          (lambda (_prompt collection &rest _)
            (setq seen (all-completions "" collection))
            "q0")
        (tr-pick-stop))
      (should-not (member ".. (end tour)" seen)))))

;;;; Nested tours that hide the end entry

(ert-deftest tr-pick-stop-keeps-up-entry-for-nested-tours-that-hide-end ()
  (tr-test-with-tours
    (tr-plan-tour "i0" (ignore) :end nil :name "Inner")
    (tr-plan-tour "take-inner" (ignore) :end nil :name "Outer")
    (tr-nest-tour "Outer" "Inner" 0)
    (tr-begin-tour "Outer")
    (should (equal (mapcar #'car tr--stack) '("Inner" "Outer")))
    (let (seen)
      (tr-test-with-stub completing-read
          (lambda (_prompt collection &rest _)
            (setq seen (all-completions "" collection))
            "i0")
        (tr-pick-stop))
      (should (member ".. (up to Outer)" seen)))))

(ert-deftest tr-pick-stop-show-end-still-wins-without-an-override ()
  (tr-test-with-tours
    (let ((tr-pick-stop-show-end nil))
      (tr-plan-tour "only" (ignore) :name "T")
      (tr-begin-tour "T")
      (let (seen)
        (tr-test-with-stub completing-read
            (lambda (_prompt collection &rest _)
              (setq seen (all-completions "" collection))
              "only")
          (tr-pick-stop))
        (should-not (member ".. (end tour)" seen))))))

(ert-deftest tr-buffer-tour-hides-the-end-entry ()
  (tr-test-with-tours
    (let ((tr-buffer-tour-hide-end t))
      (tr-create-buffer-tour "Files" '("/tmp/a.el"))
      (should (plist-member (gethash "Files" tr--tours) :end))
      (should-not (plist-get (gethash "Files" tr--tours) :end)))))

(ert-deftest tr-buffer-tour-hide-end-can-be-turned-off ()
  (tr-test-with-tours
    (let ((tr-buffer-tour-hide-end nil))
      (tr-create-buffer-tour "Files" '("/tmp/a.el"))
      (should-not (plist-member (gethash "Files" tr--tours) :end)))))

(ert-deftest tr-buffer-tour-menu-has-no-end-entry ()
  (tr-test-with-tours
    (let ((tr-buffer-tour-menus t)
          (tr-buffer-tour-hide-end t))
      (tr-create-buffer-tour "Files" '("/tmp/a.el" "/tmp/b.el"))
      (let (seen)
        (tr-test-with-stub completing-read
            (lambda (_prompt collection &rest _)
              (setq seen (all-completions "" collection))
              "a.el")
          (tr-begin-tour "Files"))
        (should-not (member ".. (end tour)" seen))
        (should (member "a.el" seen))))))

(ert-deftest tr-keyword-code-forwards-all-but-name ()
  (should (equal (tr--keyword-code '(:name "T" :end nil :menu t))
                 '(:end nil :menu t)))
  (should (equal (tr--keyword-code '(:on-error skip)) '(:on-error skip)))
  (should (null (tr--keyword-code nil)))
  (should (equal (tr--keyword-code '(:end)) '(:end nil))))

; dangling keyword

(ert-deftest tr-plan-tour-forwards-extra-keywords ()
  (tr-test-with-tours
    (let ((tour (tr-plan-tour "x" (ignore) :end nil :menu t :name "K")))
      (should (plist-member tour :end))
      (should-not (plist-get tour :end))
      (should (eq (plist-get tour :menu) t))
      (should (equal (plist-get tour :name) "K")))))

(ert-deftest tr-plan-tour-forwards-unknown-keywords ()
  "A key the package does not know about is still stored, for forward compat."
  (tr-test-with-tours
    (let ((tour (tr-plan-tour "x" (ignore) :future-knob "v" :name "F")))
      (should (equal (plist-get tour :future-knob) "v")))))

(ert-deftest tr-plan-tour-default-name-survives-extra-keywords ()
  (tr-test-with-tours
    (let ((tour (tr-plan-tour "x" (ignore) :end nil)))
      (should (stringp (plist-get tour :name))))))

(ert-deftest tr-nest-tour-preserves-the-childs-end-setting ()
  "The nested plist is data, so `:end nil' must survive being copied in."
  (tr-test-with-tours
    (tr-plan-tour "i0" (ignore) :end nil :name "Inner")
    (tr-plan-tour "take-inner" (ignore) :name "Outer")
    (tr-nest-tour "Outer" "Inner")
    (let ((form (plist-get (nth 1 (tr--stops "Outer")) :form)))
      (should (plist-member (cadr form) :end))
      (should-not (plist-get (cadr form) :end)))))

;;;; Descending into a name that was never registered

(ert-deftest tr-descend-signals-for-an-unregistered-tour ()
  "Pins today's contract: a stop may only return a *registered* tour."
  (tr-test-with-tours
    (should-error (tr--descend "Inner") :type 'user-error)))

(ert-deftest tr-switch-tour-replaces-in-place-and-re-anchors-the-origin ()
  (tr-test-with-tours
    (tr-plan-tour "a0" (ignore) :name "A")
    (tr-plan-tour "b0" (ignore) "b1" (ignore) :name "B")
    (tr-begin-tour "A")
    (let ((here (current-buffer))
          (anchor (point)))
      (goto-char (point-max))           ; move after the first tour started
      (tr-test-with-stub completing-read
          (lambda (&rest _) "b1")
        (tr-switch-tour "B"))
      (should (equal (mapcar #'car tr--stack) '("B")))
      (should (eq (car tr--origin) here))
      (should (= (cadr tr--origin) (point-max)))   ; not the original anchor
      (tr-end-tour)
      (should (= (point) (point-max))))))

;;;; Switching tours DWIM

(ert-deftest tr-switch-tour-dwim-shows-the-menu-without-picking ()
  (tr-test-with-tours
    (tr-plan-tour "first" (ignore) "second" (ignore) :name "T")
    (tr-begin-tour "T")
    (let ((picked nil) (shown nil))
      (tr-test-with-stub tr-pick-tour
          (lambda () (setq picked t) "T")
        (tr-test-with-stub tr-pick-stop
            (lambda () (setq shown t))
          (tr-switch-tour-dwim)))
      (should-not picked)
      (should shown)
      (should (equal (mapcar #'car tr--stack) '("T"))))))

(ert-deftest tr-switch-tour-dwim-leaves-a-subtour-current ()
  "Nested in B under A, the menu shown is B's and nothing is popped."
  (tr-test-with-tours
    (tr-test-build-nested)
    (tr-begin-tour "A" 2)               ; descends into B at b0
    (let ((origin tr--origin) (shown nil))
      (tr-test-with-stub tr-pick-stop (lambda () (setq shown t))
        (tr-switch-tour-dwim))
      (should shown)
      (should (equal (mapcar #'car tr--stack) '("B" "A")))
      (should (eq tr--origin origin)))))

(ert-deftest tr-switch-tour-dwim-does-not-restart-a-running-tour ()
  "A second press must not re-anchor the origin or reset the index."
  (tr-test-with-tours
    (tr-plan-tour "first" (ignore) "second" (ignore) :name "T")
    (tr-begin-tour "T")
    (let ((origin tr--origin))
      (tr-test-with-stub tr-pick-stop (lambda () nil)
        (tr-test-with-stub tr-pick-tour
            (lambda () (user-error "the picker should not have run"))
          (tr-switch-tour-dwim)))
      (should (eq tr--origin origin))
      (should (= 0 (cdr (car tr--stack)))))))

(ert-deftest tr-switch-tour-dwim-picks-and-starts-fresh-with-a-prefix ()
  (tr-test-with-tours
    (tr-plan-tour "first" (ignore) "second" (ignore) :name "T")
    (tr-begin-tour "T")
    (let ((origin tr--origin))
      (tr-test-with-stub tr-pick-tour (lambda () "T")
        (tr-test-with-stub completing-read (lambda (&rest _) "second")
          (tr-switch-tour-dwim '(4))))
      (should-not (eq tr--origin origin))     ; fresh start re-anchored it
      (should (= 1 (cdr (car tr--stack)))))))

(ert-deftest tr-switch-tour-dwim-picks-when-no-tour-is-running ()
  (tr-test-with-tours
    (tr-plan-tour "only" (ignore) :name "T")
    (let ((picked nil))
      (tr-test-with-stub tr-pick-tour
          (lambda () (setq picked t) "T")
        (tr-test-with-stub completing-read (lambda (&rest _) "only")
          (tr-switch-tour-dwim)))
      (should picked)
      (should (equal (mapcar #'car tr--stack) '("T"))))))

(ert-deftest tr-switch-tour-dwim-leaves-a-running-tour-alone-on-cancel ()
  (tr-test-with-tours
    (tr-plan-tour "first" (ignore) "second" (ignore) :name "T")
    (tr-begin-tour "T")
    (let ((origin tr--origin))
      (tr-test-with-stub tr-pick-tour (lambda () nil)
        (tr-switch-tour-dwim '(4)))
      (should (equal (mapcar #'car tr--stack) '("T")))
      (should (eq tr--origin origin)))))

;;;; Preview evaluation

(ert-deftest tr-preview-eval-returns-a-buffer-cons ()
  (tr-test-with-tours
    (let ((buf (get-buffer-create " *tr-safe*")))
      (unwind-protect
          (let ((target (tr--preview-eval
                         (list :label "x"
                               :form (list 'get-buffer-create " *tr-safe*")))))
            (should (consp target))
            (should (eq (car target) buf))
            (should (= 1 (cdr target))))
        (kill-buffer buf)))))

(ert-deftest tr-preview-eval-is-nil-when-nothing-happened ()
  (tr-test-with-tours
    (should (null (tr--preview-eval (list :label "x" :form '(ignore)))))))

(ert-deftest tr-preview-eval-swallows-errors ()
  (tr-test-with-tours
    (should (null (tr--preview-eval (list :label "x" :form '(error "bang")))))))

(ert-deftest tr-preview-eval-notices-a-buffer-switch ()
  "A body that only navigates still has somewhere to preview."
  (tr-test-with-tours
    (let ((other (get-buffer-create " *tr-other*"))
          (origin (current-buffer)))
      (unwind-protect
          (let ((target (tr--preview-eval
                         (list :label "x"
                               :form (list 'switch-to-buffer
                                           (list 'get-buffer-create
                                                 " *tr-other*"))))))
            (should (consp target))
            (should (eq (car target) other)))
        (switch-to-buffer origin)
        (kill-buffer other)))))

(ert-deftest tr-preview-eval-records-a-new-buffer ()
  (tr-test-with-tours
    (unwind-protect
        (progn
          (tr--preview-eval
           (list :label "x" :form (list 'get-buffer-create " *tr-new*")))
          (should (memq (get-buffer " *tr-new*") tr--preview-created)))
      (when (get-buffer " *tr-new*") (kill-buffer " *tr-new*")))))

(ert-deftest tr-preview-eval-records-buffers-even-when-the-body-fails ()
  (tr-test-with-tours
    (unwind-protect
        (progn
          (tr--preview-eval
           (list :label "x"
                 :form '(progn (get-buffer-create " *tr-half*")
                               (error "bang"))))
          (should (memq (get-buffer " *tr-half*") tr--preview-created)))
      (when (get-buffer " *tr-half*") (kill-buffer " *tr-half*")))))

;;;; Preview cleanup

(ert-deftest tr-preview-teardown-kills-created-buffers ()
  (tr-test-with-tours
    (let ((buf (get-buffer-create " *tr-created*")))
      (setq tr--preview-created (list buf))
      (tr--preview-teardown)
      (should-not (buffer-live-p buf)))))

(ert-deftest tr-preview-teardown-spares-modified-buffers ()
  "Killing a modified buffer would prompt, and a preview must not prompt."
  (tr-test-with-tours
    (let ((buf (get-buffer-create " *tr-dirty*")))
      (unwind-protect
          (progn
            (with-current-buffer buf (insert "work in progress"))
            (setq tr--preview-created (list buf))
            (tr--preview-teardown)
            (should (buffer-live-p buf)))
        (kill-buffer buf)))))

(ert-deftest tr-preview-teardown-spares-buffers-that-already-existed ()
  "Only buffers the preview itself created are ever candidates."
  (tr-test-with-tours
    (let ((buf (get-buffer-create " *tr-mine*")))
      (unwind-protect
          (progn
            (tr--preview-teardown)
            (should (buffer-live-p buf)))
        (kill-buffer buf)))))

(ert-deftest tr-preview-teardown-clears-its-record ()
  (tr-test-with-tours
    (setq tr--preview-created (list (get-buffer-create " *tr-x*")))
    (tr--preview-teardown)
    (should (null tr--preview-created))
    (should (null tr--preview-restore))
    (should (null tr--preview-window))))

(ert-deftest tr-preview-setup-clears-a-stale-record ()
  (tr-test-with-tours
    (setq tr--preview-last "stale"
          tr--preview-created (list (get-buffer-create " *tr-stale*")))
    (unwind-protect
        (tr-test-with-stub tr--preview-update (lambda () nil)
          (tr--preview-setup))
      (remove-hook 'post-command-hook #'tr--preview-update t)
      (when (get-buffer " *tr-stale*") (kill-buffer " *tr-stale*")))
    (should (null tr--preview-last))
    (should (null tr--preview-created))))

;;;; Preview targets

(ert-deftest tr-preview-target-runs-a-stop-marked-safe ()
  (tr-test-with-tours
    (let ((buf (get-buffer-create " *tr-safe*")))
      (unwind-protect
          (let ((target (tr--preview-target
                         (list :label "x" :preview t
                               :form (list 'get-buffer-create " *tr-safe*")))))
            (should (consp target))
            (should (eq (car target) buf)))
        (kill-buffer buf)))))

(ert-deftest tr-preview-target-falls-back-when-a-safe-stop-does-nothing ()
  (tr-test-with-tours
    (let ((target (tr--preview-target
                   (list :label "x" :preview t :form '(ignore)))))
      (should (stringp target))
      (should (string-match-p "Will run" target)))))

(ert-deftest tr-preview-target-does-not-run-an-undeclared-stop ()
  (tr-test-with-tours
    (tr--preview-target (list :label "x"
                              :form '(setq tr-test-log (cons 'ran tr-test-log))))
    (should-not tr-test-log)))

(ert-deftest tr-preview-target-does-not-run-when-a-function-previews ()
  (tr-test-with-tours
    (let ((target (tr--preview-target
                   (list :label "x"
                         :preview (lambda (_stop) "custom")
                         :form '(setq tr-test-log (cons 'ran tr-test-log))))))
      (should-not tr-test-log)
      (should (equal target "custom")))))

(ert-deftest tr-preview-target-ignores-a-preview-value-that-is-not-t ()
  "`:preview' must be t or a function; anything else is inert."
  (tr-test-with-tours
    (let ((target (tr--preview-target
                   (list :label "x" :preview 'yes
                         :form '(setq tr-test-log (cons 'ran tr-test-log))))))
      (should-not tr-test-log)
      (should (stringp target)))))

(defmacro tr-test-in-minibuffer (&rest body)
  "Evaluate BODY with a minibuffer active, then leave it.
BODY runs while the minibuffer window is selected, which is the context
`post-command-hook' previews actually run in and the one ordinary buffer tests
never reach.  `exit-minibuffer' in the setup hook ends the read immediately,
so no input is required."
  (declare (indent 0))
  `(let (result)
     (minibuffer-with-setup-hook
         (lambda ()
           (setq result (progn ,@body))
           (exit-minibuffer))
       (read-string "tr-test: "))
     result))

(ert-deftest tr-preview-show-keeps-the-minibuffer-selected ()
  "Displaying a preview must not strand point in the preview buffer."
  (let ((target (get-buffer-create " *tr-preview-target*"))
        before
        after)
    (unwind-protect
        (tr-test-in-minibuffer
         (setq before (selected-window))
         (tr--preview-show (cons target 1))
         (setq after (selected-window)))
      (kill-buffer target))
    (should (window-minibuffer-p before))
    (should (eq before after))))

(ert-deftest tr-preview-show-does-not-move-the-minibuffer-point ()
  "The prompt must stay usable: point in the minibuffer is untouched."
  (let ((target (get-buffer-create " *tr-preview-target*"))
        before
        after)
    (unwind-protect
        (tr-test-in-minibuffer
         (setq before (point))
         (tr--preview-show (cons target 1))
         (setq after (point)))
      (kill-buffer target))
    (should (= before after))))

(ert-deftest tr-preview-eval-keeps-the-minibuffer-selected ()
  "A follow that switches buffers must not take the minibuffer with it."
  (let ((other (get-buffer-create " *tr-eval-target*"))
        before
        after)
    (unwind-protect
        (tr-test-in-minibuffer
         (setq before (selected-window))
         (tr--preview-eval
          (list :label "x"
                :form (list 'switch-to-buffer
                            (list 'get-buffer-create " *tr-eval-target*"))))
         (setq after (selected-window)))
      (kill-buffer other))
    (should (window-minibuffer-p before))
    (should (eq before after))))

(provide 'touring-tests)
;;; touring-tests.el ends here
