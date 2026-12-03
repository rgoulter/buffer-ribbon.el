#!/usr/bin/env bash
emacs -batch \
      -l ert \
      --eval "(progn (require 'package) (add-to-list 'package-archives '(\"melpa\" . \"https://melpa.org/packages/\") t) (package-initialize) (unless (package-installed-p 'dash) (package-refresh-contents) (package-install 'dash)))" \
      -l buffer-ribbon.el \
      -l test/test-helper.el \
      -l test/buffer-ribbon-test.el \
      -f ert-run-tests-batch-and-exit
