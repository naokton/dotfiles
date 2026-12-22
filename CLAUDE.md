# dotfiles

- After changing `.emacs.d/user-lisp/claude-reader.el`, run its tests from the
  repository's root, and add one for each bug fixed:

  ```sh
  emacs -Q --batch -L .emacs.d/user-lisp \
    -l .emacs.d/test/claude-reader-test.el -f ert-run-tests-batch-and-exit
  ```

- Inside Emacs, `emacs` is aliased to `emacsclient -n`. Use the real binary for
  batch runs (see `EMACS_APP` in `.zshrc`).
