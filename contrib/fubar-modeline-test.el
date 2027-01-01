;;; fubar-modeline-test.el --- Fubar AIF display -*- lexical-binding: t; -*-

(require 'ert)
(require 'fubar)

(ert-deftest fubar-modeline-only-shows-a-cached-signal ()
  (let ((global-mode-string nil)
        (fubar-modeline-mode nil)
        (fubar--last-aif-line nil)
        (fubar--modeline-string nil)
        (fubar--current-session nil)
        (fubar--current-turn nil)
        (fubar--selected-pattern nil)
        (fubar--candidates nil))
    (fubar-modeline-mode 1)
    ;; A list starting with a symbol is a conditional, not a sequence.
    (should (equal global-mode-string '("" fubar--modeline-string)))
    (should-not fubar--modeline-string)
    (fubar-modeline-mode -1)
    (should-not fubar--modeline-string)
    (setq fubar--last-aif-line " [aif] turn/select G=0.500")
    (fubar-modeline-mode 1)
    (should (equal fubar--modeline-string " [aif] turn/select G=0.500"))
    (fubar-reset)
    (should-not fubar--modeline-string)))

;;; fubar-modeline-test.el ends here
