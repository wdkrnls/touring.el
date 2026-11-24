# touring.el

This package provides a facility for interactively touring around Emacs: the user defines an ordered list of actions generating "stops", then switches between "stops" either forwards, backwards, or by jumping between arbitrary stops via a `completing-read` menu. Tours are nestable within tours. So, you can take tours inside of tours inside of tours.

## What a tour is

A tour is a plist:

```elisp
(:name "Demo" :stops (...) :on-error skip)
```

Each stop is also a plist:

```elisp
(:label "Open foo.el" :form (find-file "foo.el") :on-error skip :preview fn)
```

`:form` is **data**, not a closure. It is `eval`'ed when the stop runs. That is
what makes tours printable, readable, editable as plain sexps, and savable to
disk without any serialization layer.

## Quick start

Define a tour like so:

```elisp
(tr-plan-tour
  "Open your init.el"  (find-file user-init-file)
  "Show the manual"    (progn (info "(emacs)Intro")
                              (highlight-lines-matching-regexp
                               "custom" 'ansi-color-inverse)
                              (search-forward "efficiency"))
  "Switch to the scratch buffer" (switch-to-buffer "*scratch*")
  :name "Example Tour")
```

* `M-x tr-take-tour`    ; pick it from the menu and start
* `M-x tr-switch-tour   ; pick a new tour and start from it's menu
* `M-x tr-next-stop`    ; walk forward
* `M-x tr-prev-stop`    ; walk back (re-runs the stop's body)
* `M-x tr-pick-stop`    ; choose any stop by name
* `M-x tr-end-tour`     ; return to where you started

`tr-end-tour` always returns to the buffer and point where the *outermost*
tour started; nested starts never overwrite that origin.

## Planning tours

`tr-plan-tour` takes alternating label/action pairs followed by keywords:

- `:name` — the tour's name. Defaults to a hash of the stop data, so identical
  tours planned twice collide on purpose. Re-planning a name replaces it.
- `:on-error` — the default error policy for this tour's stops.

Labels are evaluated where the tour is planned, so `(let ((n "Sub")) ...)` works
for `:name` and for label strings. Action forms are quoted, not evaluated.

A bare nested `tr-plan-tour` action is planned *eagerly* and stored as data:

```elisp
(tr-plan-tour
  "Draw some ovals"
  (progn
    (switch-to-buffer (get-buffer-create "*Draw an Owl*"))
    (erase-buffer)
    (insert "Draw some ovals:\n\n")
    (insert tr-example-ovals "\n")
    (insert tr-example-ovals))
  "Draw the rest of the owl"
  (progn
    (switch-to-buffer (get-buffer-create "*Draw an Owl*"))
    (erase-buffer)
    (insert "Draw the rest of the owl:\n\n")
    (insert tr-example-owl))
  :name "Draw an Owl")
```

A sub-tour registers immediately (so its `:name` must be resolvable at planning time) and the nesting stop is recognisable by `tr-raise-tour`, which inlines a sub-tour's stops wherever another tour nests it. Note that the code is quoted but not run, so there needs to be a little bit of duplication to capture buffer objects unless you make a defvar, i.e., for the `"*Draw an Owl*"` string.

## Navigation is linear

Given a parent tour `A0, [take B], A2` and a sub-tour `B0, B1`, the unrolled
order is `A0 → B0 → B1 → A2`:

- `tr-next-stop` past `B1` leaves `B` and resumes `A` at `A2`.
- `tr-prev-stop` from `B0` leaves `B` and lands on `A0` — the stop *before*
  the one that spawned `B`, rewound into the deepest last stop there.
- Reaching the end of the outermost tour ends it.
- Running off the end of a sub-tour returns to the parent automatically.

Because stops are re-run, `tr-prev-stop` through a tour that compiles or shells
out will do so again. That is intentional.

## The stop menu

`tr-pick-stop` shows the current tour's stops with `n/N` position and a preview
of the action form, plus a `..` entry that ascends to the parent tour's menu
(or ends the tour at the outermost level). Annotation is plain
`annotation-function` metadata, so vertico/consult users get it for free.

Previews are best-effort and never evaluate a stop body:

- a stop's `:preview` function is called, if present;
- visit-shaped forms (`tr-visit-buffer`, `find-file`, `switch-to-buffer` with a
  literal argument) preview the buffer, borrowing an ordinary window — never
  the selected one, and never the minibuffer;
- anything else previews the form itself under "Will run".

Set `tr-preview-open-files` if you want unvisited files opened to show content.

## Tour menu

`tr-pick-tour` reads from `tr-tour-menu`, a user-customizable hierarchy of
names and `(LABEL . CHILDREN)` groups, with `..` to ascend without restarting
the command. Tours missing from the menu are listed under "Other tours" unless
`tr-menu-show-unlisted` is nil.

## Errors

A failing stop resolves its policy in order: the stop's `:on-error`, then its
tour's `:on-error`, then `tr-error-policy` (`ask` by default). Policies are
`skip`, `retry`, `abort`, or `ask`.

## Buffer tours

`M-x tr-buffer-tour` reads a name, then opens a dedicated editor buffer:

| key | action |
| --- | --- |
| `a` | add a live buffer |
| `f` | add a file |
| `d` | delete the selected entry |
| `n` / `p` | move the selection |
| `M-n` / `M-p` | reorder |
| `RET`, `C-c C-c` | accept |
| `q`, `C-c C-k` | cancel |

Entries may be buffer objects, buffer names, file names, or
`(BUFFER-OR-FILE . POSITION)` conses; saving a tour to disk stores names and
paths, so prefer those in tours you intend to persist.

## Inspecting and editing

- `tr-edit-tour` opens a tour as a sexp; edit and commit with `C-c C-c`
  (`tr-commit-tour`).
- `tr-add-tour` appends a stop, defaulting to the current tour.
- `tr-nest-tour` inserts a sub-tour stop at an index.
- `tr-raise-tour` inlines a sub-tour into every tour that nests it.
- `tr-remove-tour` unregisters a tour and offers to delete its file.

## Persistence

`tr-save-tour` writes one `.eld` file per tour under `tr-tour-directory`
(default `~/.emacs.d/touring/`); `tr-load-tours` reads them back.
`tr-write-tour` prompts for an explicit path. Tour names are sanitized for
filenames, so `Demo/One` becomes `Demo_One.eld`.

## Starting a tour programmatically

```elisp
(tr-begin-tour "Example Tour")            ; first stop
(tr-begin-tour "Example Tour" 3)          ; third stop
(tr-begin-tour "Example Tour" "Open foo.el")   ; by label
(tr-begin-tour "Example Tour" 1 '("Sub" . 2)) ; descend into a sub-tour
```

`PATH` elements are sub-tour names or `(NAME . INDEX)` conses, applied in
order. `tr-take-tour` reads the tour from the menu and takes the start index
from the numeric prefix argument.

## Caveat: null lexical environment

Stop bodies are evaluated with `(eval FORM t)`, so they see **special**
variables (`defvar`, `defcustom`) but not `let` bindings. Plan tours where the
data lives in special variables, or build the form so it needs nothing from
surrounding lexical scope.

## Tests

```sh
emacs -Q --batch -L . -l touring-tests.el -f ert-run-tests-batch-and-exit
```

## Status

The basics are implemented. The package was written in order to implement some planned functionality in [concept.el](https://github.com/wdkrnls/concept.el). Some further iterations to ensure that functionality is achievable might be needed.

