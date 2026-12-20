;;; test-clix.el --- ERT tests for clix.el -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; Unit tests for `register-clix-flag' macro and CLI flag handling.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'clix)

(defvar argi)
(defvar command-line-args-left)
(defvar test-hook nil)

(ert-deftest clix-test/register-flag-consumes-argument ()
  "Test that `register-clix-flag' with :consume t sets clix-arg-<name> and pops command-line-args-left."
  (let ((command-line-functions nil))
    (register-clix-flag test-consume
      :flag "--test-consume"
      :doc "Test consuming flag."
      :consume t)

    (should (boundp 'clix-arg-test-consume))
    (should (fboundp 'cli/test-consume))
    (should (memq 'cli/test-consume command-line-functions))

    (let ((argi "--test-consume")
          (command-line-args-left '("my-value" "extra-arg")))
      (should (cli/test-consume))
      (should (equal clix-arg-test-consume "my-value"))
      (should (equal command-line-args-left '("extra-arg"))))))

(ert-deftest clix-test/register-flag-no-consume ()
  "Test that `register-clix-flag' with :consume nil does not consume from command-line-args-left."
  (let ((command-line-functions nil)
        (triggered nil))
    (register-clix-flag test-no-consume
      :flag "--test-toggle"
      :doc "Test toggle flag."
      :consume nil
      :handler (setq triggered t))

    (should (fboundp 'cli/test-no-consume))
    (should-not (boundp 'clix-arg-test-no-consume))

    (let ((argi "--test-toggle")
          (command-line-args-left '("keep-this")))
      (should (cli/test-no-consume))
      (should (eq triggered t))
      (should (equal command-line-args-left '("keep-this"))))))

(ert-deftest clix-test/register-flag-custom-var ()
  "Test that `register-clix-flag' with explicit :var sets the custom symbol."
  (let ((command-line-functions nil))
    (register-clix-flag test-custom-var
      :flag "--test-custom"
      :doc "Test custom variable flag."
      :var my-custom-cli-var
      :consume t)

    (should (boundp 'my-custom-cli-var))

    (let ((argi "--test-custom")
          (command-line-args-left '("custom-val")))
      (should (cli/test-custom-var))
      (should (equal my-custom-cli-var "custom-val"))
      (should (null command-line-args-left)))))

(ert-deftest clix-test/register-flag-immediate-action ()
  "Test that :action executes immediately when :hook is nil."
  (let ((command-line-functions nil)
        (action-executed nil))
    (register-clix-flag test-immediate
      :flag "--test-imm"
      :doc "Test immediate action."
      :consume t
      :hook nil
      :action (setq action-executed (format "ran with %s" clix-arg-test-immediate)))

    (let ((argi "--test-imm")
          (command-line-args-left '("payload")))
      (should (cli/test-immediate))
      (should (equal action-executed "ran with payload")))))

(ert-deftest clix-test/register-flag-hooked-action ()
  "Test that :action registers on hook when :hook is specified."
  (let ((command-line-functions nil)
        (test-hook nil)
        (action-executed nil))
    (register-clix-flag test-hooked
      :flag "--test-hook"
      :doc "Test hooked action."
      :consume t
      :hook 'test-hook
      :action (setq action-executed clix-arg-test-hooked))

    (should (fboundp 'cli/test-hooked-run))
    (should (memq 'cli/test-hooked-run test-hook))

    (let ((argi "--test-hook")
          (command-line-args-left '("hook-value")))
      (should (cli/test-hooked))
      (should-not action-executed)
      (run-hooks 'test-hook)
      (should (equal action-executed "hook-value")))))

(ert-deftest clix-test/unmatched-flag-returns-nil ()
  "Test that command handler returns nil when argi does not match."
  (let ((command-line-functions nil))
    (register-clix-flag test-mismatch
      :flag "--match-me"
      :doc "Mismatch test."
      :consume nil)

    (let ((argi "--other-flag")
          (command-line-args-left '("dont-touch")))
      (should-not (cli/test-mismatch))
      (should (equal command-line-args-left '("dont-touch"))))))

(ert-deftest clix-test/exact-and-attached-values ()
  (let ((command-line-functions nil))
    (register-clix-flag test-exact
      :flag "--test-exact"
      :doc "Test value."
      :consume t)

    (let ((argi "--test-exact=foo") (command-line-args-left '("keep")))
      (should (cli/test-exact))
      (should (equal clix-arg-test-exact "foo"))
      (should (equal command-line-args-left '("keep"))))

    (let ((argi "--test-exact=a=b") (command-line-args-left '("keep")))
      (should (cli/test-exact))
      (should (equal clix-arg-test-exact "a=b"))
      (should (equal command-line-args-left '("keep"))))

    (let ((argi "--test-exact") (command-line-args-left nil))
      (should-error (cli/test-exact) :type 'user-error))))

(ert-deftest clix-test/final-and-hooked-switch ()
  (let ((test-hook nil) (command-line-functions nil) (exits nil) (ran nil))
    (register-clix-flag test-final :flag "--test-final" :consume nil
      :hook 'test-hook :action (setq ran t) :final ran)
    (cl-letf (((symbol-function 'kill-emacs) (lambda (code &rest _) (push code exits))))
      (run-hooks 'test-hook)
      (should-not ran)
      (let ((argi "--test-final")) (should (cli/test-final)))
      (run-hooks 'test-hook)
      (should ran)
      (should (equal exits '(0)))
      (run-hooks 'test-hook)
      (should (equal exits '(0))))))

(ert-deftest clix-test/help-and-subcommands ()
  (register-clix-flag sample-flag
    :flag "--sample-flag" :doc "Sample flag for help." :consume t)
  (let ((output (with-output-to-string (clix-help))))
    (should (string-match-p (regexp-quote "--clix-help") output))
    (should-not (string-match-p "^  --help\n" output))
    (should (string-match-p (regexp-quote "--sample-flag VALUE") output)))
  (let ((argi "help") (called nil))
    (cl-letf (((symbol-function 'kill-emacs) (lambda (&rest _) (setq called t))))
      (with-output-to-string (should (cli/help-command)))
      (should called))))

(ert-deftest clix-test/autoload-expansion-lazy-dispatch ()
  "Autoloaded `register-clix-flag' defers loading its library until flag match."
  (skip-unless (assq 'autoload-macro macro-declarations-alist))
  (let* ((tmp-dir (make-temp-file "clix-autoload-" t))
         (src-file (expand-file-name "clix-lazy-sample.el" tmp-dir))
         (autoloads-file (expand-file-name "clix-lazy-sample-autoloads.el" tmp-dir))
         (load-path (cons tmp-dir load-path))
         (command-line-functions nil)
         (clix--entries (copy-sequence clix--entries))
         (clix--autoload-handlers nil))
    (unwind-protect
        (progn
          (with-temp-file src-file
            (insert ";;; clix-lazy-sample.el --- Sample -*- lexical-binding: t; -*-\n"
                    "(require 'clix)\n"
                    "(defvar clix-lazy-sample-ran nil)\n"
                    ";;;###autoload\n"
                    "(register-clix-flag lazy-sample\n"
                    "  :flag \"--lazy-sample\"\n"
                    "  :doc \"Lazy sample flag.\"\n"
                    "  :action (setq clix-lazy-sample-ran clix-arg-lazy-sample))\n"
                    "(provide 'clix-lazy-sample)\n"))
          (require 'loaddefs-gen)
          (loaddefs-generate tmp-dir autoloads-file)
          (load autoloads-file nil t)
          (should-not (featurep 'clix-lazy-sample))
          (should (autoloadp (symbol-function 'cli/lazy-sample)))
          (should (memq #'clix-dispatch command-line-functions))
          (should (string-match-p "--lazy-sample VALUE"
                                  (with-output-to-string (clix-help))))
          (let ((argi "--other") (command-line-args-left '("keep")))
            (should-not (clix-dispatch))
            (should-not (featurep 'clix-lazy-sample))
            (should (equal command-line-args-left '("keep"))))
          (let ((argi "--lazy-sample") (command-line-args-left '("payload")))
            (should (clix-dispatch))
            (should (featurep 'clix-lazy-sample))
            (should (equal (symbol-value 'clix-lazy-sample-ran) "payload"))
            (should-not (assq 'lazy-sample clix--autoload-handlers))
            (should (memq #'cli/lazy-sample command-line-functions))))
      (when (featurep 'clix-lazy-sample)
        (unload-feature 'clix-lazy-sample t))
      (delete-directory tmp-dir t))))

(ert-deftest clix-test/register-autoload-dispatch ()
  "Cross-version `clix-register-autoload' defers loading until flag match."
  (let* ((tmp-dir (make-temp-file "clix-manual-autoload-" t))
         (src-file (expand-file-name "clix-manual-sample.el" tmp-dir))
         (load-path (cons tmp-dir load-path))
         (command-line-functions nil)
         (clix--entries (copy-sequence clix--entries))
         (clix--autoload-handlers nil))
    (unwind-protect
        (progn
          (with-temp-file src-file
            (insert ";;; clix-manual-sample.el --- Sample -*- lexical-binding: t; -*-\n"
                    "(require 'clix)\n"
                    "(defvar clix-manual-sample-ran nil)\n"
                    "(defun cli/manual-sample ()\n"
                    "  (when (clix--flag-match-p \"--manual-sample\" t)\n"
                    "    (setq clix-manual-sample-ran (pop command-line-args-left))\n"
                    "    t))\n"
                    "(provide 'clix-manual-sample)\n"))
          (autoload 'cli/manual-sample "clix-manual-sample")
          (clix-register-autoload 'manual-sample "--manual-sample"
                                  "Manual sample flag." t #'cli/manual-sample)
          (should-not (featurep 'clix-manual-sample))
          (should (memq #'clix-dispatch command-line-functions))
          (let ((argi "--other") (command-line-args-left '("keep")))
            (should-not (clix-dispatch))
            (should-not (featurep 'clix-manual-sample))
            (should (equal command-line-args-left '("keep"))))
          (let ((argi "--manual-sample") (command-line-args-left '("payload")))
            (should (clix-dispatch))
            (should (featurep 'clix-manual-sample))
            (should (equal (symbol-value 'clix-manual-sample-ran) "payload"))))
      (when (featurep 'clix-manual-sample)
        (unload-feature 'clix-manual-sample t))
      (delete-directory tmp-dir t))))

(provide 'test-clix)
;;; test-clix.el ends here
