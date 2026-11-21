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
  "Run BODY with a private tour registry, a clean stack, and a fresh log."
  (declare (indent 0))
  `(let ((tr--tours (make-hash-table :test #'equal))
         (tr--stack nil)
         (tr--origin nil)
         (tr--current-tour nil)
         (tr--preview-table nil)
         (tr--preview-window nil)
         (tr--preview-restore nil)
         (tr-test-log nil))
     ,@body))

(defun tr-test-build-nested ()
  "Register tour A with a nested tour B at its second stop.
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

(ert-deftest tr-plan-tour-plans-a-nested-tour-eagerly ()
  (tr-test-with-tours
    (let ((sub "Sub"))                  ; resolved at plan time, not run time
      (tre-plan-tour-placeholder))))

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

(ert-deftest tr-stop-builds-a-plist ()
  (let ((stop (tr-stop "Visit" (tr-visit-buffer "x") :on-error 'skip)))
    (should (equal (plist-get stop :label) "Visit"))
    (should (equal (plist-get stop :form) '(tr-visit-buffer "x")))
    (should (eq (plist-get stop :on-error) 'skip))))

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

(ert-deftest tr-plan-tour-on-error-reaches-its-stops ()
  "A tour-level :on-error should be the default for its stops."
  :expected-result :failed
  (tr-test-with-tours
    (tr-plan-tour "boom" (error "bang")
                  "fine" (setq tr-test-log (cons 'fine tr-test-log))
                  :on-error 'skip
                  :name "E")
    (tr-begin-tour "E")
    (tr-next-stop)
    (should (equal tr-test-log '(fine)))))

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
    (let ((origin (current-buffer))
          (other (generate-new-buffer " *tr-other*")))
      (unwind-protect
          (progn
            (tr-plan-tour "go" (switch-to-buffer other) :name "T")
            (tr-begin-tour "T")
            (should (eq (current-buffer) other))
            (tr-end-tour)
            (should (eq (current-buffer) origin)))
        (kill-buffer other)))))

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
    (tr-begin-tour "A" 2)               ; the spawning stop, entering B at b0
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
  :expected-result :failed
  (tr-test-with-tours
    (tr-test-build-nested)
    (tr-begin-tour "A" 3)               ; a2
    (tr-prev-stop)
    (should (equal (mapcar #'car tr--stack) '("B" "A")))
    (should (= 1 (cdr (car tr--stack))))))

(ert-deftest tr-prev-stop-leaves-a-subtour-for-the-preceding-parent-stop ()
  "From a sub-tour's first stop, back should land on the stop before the spawner."
  :expected-result :failed
  (tr-test-with-tours
    (tr-test-build-nested)
    (tr-begin-tour "A" 2)               ; spawning stop, entering B at b0
    (tr-prev-stop)
    (should (equal (mapcar #'car tr--stack) '("A")))
    (should (= 0 (cdr (car tr--stack))))))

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

;;;; Editing the registry

(ert-deftest tr-add-tour-appends-a-stop ()
  (tr-test-with-tours
    (tr-plan-tour "a0" (ignore) :name "T")
    (tr-add-tour "a1" '(ignore) "T")
    (should (= 2 (length (tr--stops "T"))))
    (should (equal (plist-get (nth 1 (tr--stops "T")) :label) "a1"))))

(ert-deftest tr-nest-tour-inserts-a-nesting-stop ()
  (tr-test-with-tours
    (tr-plan-tour "a0" (ignore) :name "P")
    (tr-plan-tour "b0" (ignore) :name "C")
    (tr-nest-tour "P" "C")
    (let ((stop (nth 1 (tr--stops "P"))))
      (should (equal (plist-get stop :label) "C"))
      (should (tr--stop-nests-p stop "C")))))

(ert-deftest tr-raise-tour-inlines-the-nested-stops ()
  (tr-test-with-tours
    (tr-plan-tour "b0" (ignore) :name "B")
    (tr-plan-tour "a0" (ignore)
                  (tr-plan-tour "b0" (ignore) :name "B")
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
            (clrhash tr--tours)
            (tr-load-tours)
            (should (tr--tour-p (gethash "Saved" tr--tours)))
            (should (equal (plist-get (tr--stops "Saved") 0)
                           '(:label "one" :form (ignore))))
            (should (equal (plist-get (tr--stops "Saved") 1)
                           '(:label "two" :form (message "hi")))))
        (delete-directory tr-tour-directory t)))))

;;;; Buffer tours

(ert-deftest tr-buffer-tour-builds-visit-stops ()
  (tr-test-with-tours
    (tr-buffer-tour "Files" '("/tmp/a.el" ("/tmp/b.el" . 42)))
    (let ((stops (tr--stops "Files")))
      (should (equal (mapcar (lambda (s) (plist-get s :label)) stops)
                     '("a.el" "b.el @42")))
      (should (equal (plist-get (nth 0 stops) :form)
                     '(tr-visit-buffer (quote "/tmp/a.el"))))
      (should (equal (plist-get (nth 1 stops) :form)
                     '(tr-visit-buffer (quote ("/tmp/b.el" . 42))))))))

(ert-deftest tr-visit-buffer-visits-a-file-and-moves-point ()
  (let ((file (make-temp-file "touring" nil ".txt")))
    (unwind-protect
        (progn
          (with-temp-file file (insert "hello world\n"))
          (tr-visit-buffer (cons file 3))
          (should (equal (buffer-file-name) (expand-file-name file)))
          (should (= 3 (point))))
      (when (get-file-buffer file) (kill-buffer (get-file-buffer file)))
      (delete-file file))))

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

(provide 'touring-tests)
;;; touring-tests.el ends here
