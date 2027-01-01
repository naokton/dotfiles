# dotfiles

- After changing `.emacs.d/user-lisp/claude-reader*.el` or `markdown-table-layout.el`,
  which claude-reader uses, run their tests from the repository's root, and add one
  for each bug fixed:

  ```sh
  emacs -Q --batch -L .emacs.d/user-lisp \
    -l .emacs.d/test/claude-reader-test.el \
    -l .emacs.d/test/claude-reader-history-test.el \
    -l .emacs.d/test/markdown-table-layout-test.el -f ert-run-tests-batch-and-exit
  ```

- Inside Emacs, `emacs` is aliased to `emacsclient -n`. Use the real binary for
  batch runs (see `EMACS_APP` in `.zshrc`).
