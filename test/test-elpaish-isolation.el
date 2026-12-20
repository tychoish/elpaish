;;; test-elpaish-isolation.el --- ERT subprocess isolation tests -*- lexical-binding: t; -*-
;;; Commentary:
;; Verify subprocess state is temporary, including exit hooks.
;;; Code:
(require 'ert)
(require 'elpaish-check)
(ert-deftest elpaish-test-ert-isolates-home-and-cleans-up ()
  "Test processes use a temporary home through their exit hooks."
  (let* ((dir (make-temp-file "elpaish-isolation-test-" t))
         (file (expand-file-name "test-fixture.el" dir))
         (marker (expand-file-name "result" dir)))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "(require 'ert)\n"
                    "(ert-deftest testpkg/isolation ()\n"
                    "  (should (string-match-p \"elpaish-check-ert-\" (getenv \"HOME\")))\n"
                    "  (should (equal (file-name-as-directory (expand-file-name user-emacs-directory))\n"
                    "                 (file-name-as-directory (expand-file-name (getenv \"HOME\")))))\n"
                    "  (should (equal (expand-file-name default-directory) user-emacs-directory))\n"
                    "  (add-hook 'kill-emacs-hook\n"
                    "            (lambda () (with-temp-file " (prin1-to-string marker)
                    " (insert user-emacs-directory))\n"
                    "              (with-temp-file (expand-file-name \"history\" user-emacs-directory) (insert \"test\")))))\n"))
          (should-not (elpaish-check--ert (list file) "testpkg" nil nil))
          (should (file-exists-p marker))
          (let ((result (with-temp-buffer (insert-file-contents marker) (buffer-string))))
            (should (string-match-p "elpaish-check-ert-" result))
            (should-not (file-exists-p result))))
      (delete-directory dir t))))
(ert-deftest elpaish-test-ert-prefers-checkout-dependencies ()
  "Checkout dependencies take priority over installed packages and bytecode."
  (let* ((root (make-temp-file "elpaish-path-test-" t))
         (checkout (expand-file-name "checkout" root))
         (installed (expand-file-name "installed" root))
         (test-file (expand-file-name "test-fixture.el" root)))
    (unwind-protect
        (progn
          (make-directory checkout)
          (make-directory installed)
          (with-temp-file (expand-file-name "path-fixture.el" checkout)
            (insert "(defun path-fixture-value () 'checkout)\n(provide 'path-fixture)\n"))
          (with-temp-file (expand-file-name "path-fixture.el" installed)
            (insert "(defun path-fixture-value () 'installed)\n(provide 'path-fixture)\n"))
          (with-temp-file (expand-file-name "installed-autoloads.el" installed)
            (insert "(require 'path-fixture)\n"))
          (with-temp-file test-file
            (insert "(require 'ert)\n(require 'path-fixture)\n"
                    "(ert-deftest testpkg/path ()\n"
                    "  (should (eq (path-fixture-value) 'checkout))\n"
                    "  (should load-prefer-newer))\n"))
          (should-not (elpaish-check--ert
                       (list test-file) "testpkg" nil (list checkout installed))))
      (delete-directory root t))))

(ert-deftest elpaish-test-ert-finds-test-helpers ()
  "Tests can require helpers from their own directory regardless of file order."
  (let* ((root (make-temp-file "elpaish-helper-test-" t))
         (helper (expand-file-name "test-helper.el" root))
         (test-file (expand-file-name "test-fixture.el" root)))
    (unwind-protect
        (progn
          (with-temp-file helper
            (insert "(defun path-fixture-helper () t)\n(provide 'test-helper)\n"))
          (with-temp-file test-file
            (insert "(require 'ert)\n(require 'test-helper)\n"
                    "(ert-deftest testpkg/helper () (should (path-fixture-helper)))\n"))
          (should-not (elpaish-check--ert (list test-file helper) "testpkg" nil nil)))
      (delete-directory root t))))

(ert-deftest elpaish-test-ert-orders-autoloads-by-dependencies ()
  "Autoload files load after their declared dependencies regardless of dir order."
  (let* ((root (make-temp-file "elpaish-autoload-order-" t))
         (dep-dir (expand-file-name "alpha-consumer-1.0" root))
         (base-dir (expand-file-name "zeta-provider-1.0" root))
         (test-file (expand-file-name "test-fixture.el" root)))
    (unwind-protect
        (progn
          (make-directory dep-dir)
          (make-directory base-dir)
          (with-temp-file (expand-file-name "zeta-provider-pkg.el" base-dir)
            (insert "(define-package \"zeta-provider\" \"1.0\" \"Base\" nil)\n"))
          (with-temp-file (expand-file-name "zeta-provider.el" base-dir)
            (insert "(defvar zeta-provider-registered nil)\n"
                    "(defun zeta-provider-register (v) (push v zeta-provider-registered))\n"
                    "(provide 'zeta-provider)\n"))
          (with-temp-file (expand-file-name "zeta-provider-autoloads.el" base-dir)
            (insert "(autoload 'zeta-provider-register \"zeta-provider\")\n"))
          (with-temp-file (expand-file-name "alpha-consumer-pkg.el" dep-dir)
            (insert "(define-package \"alpha-consumer\" \"1.0\" \"Consumer\" '((zeta-provider \"1.0\")))\n"))
          (with-temp-file (expand-file-name "alpha-consumer-autoloads.el" dep-dir)
            (insert "(zeta-provider-register 'from-consumer)\n"))
          (with-temp-file test-file
            (insert "(require 'ert)\n"
                    "(ert-deftest testpkg/autoload-order ()\n"
                    "  (should (equal zeta-provider-registered '(from-consumer))))\n"))
          (should-not (elpaish-check--ert
                       (list test-file) "testpkg" nil (list dep-dir base-dir))))
      (delete-directory root t))))

(ert-deftest elpaish-test-check-package-excludes-installed-self ()
  "Preflight skips installed copies of the package under test."
  (let* ((root (make-temp-file "elpaish-exclude-self-" t))
         (elpa-dir (expand-file-name "elpa" root))
         (old-self-dir (expand-file-name "demo-20261216.100654" elpa-dir))
         (other-dir (expand-file-name "demo-extra-1.0" elpa-dir))
         (checkout-dir (expand-file-name "demo.el" root))
         (test-dir (expand-file-name "test" checkout-dir)))
    (unwind-protect
        (progn
          (make-directory old-self-dir t)
          (make-directory other-dir t)
          (make-directory test-dir t)
          (with-temp-file (expand-file-name "demo-pkg.el" old-self-dir)
            (insert "(define-package \"demo\" \"20261216.100654\" \"Old\" nil)\n"))
          (with-temp-file (expand-file-name "demo-autoloads.el" old-self-dir)
            (insert "(defvar demo-map (let ((m (make-sparse-keymap))) m))\n"))
          (with-temp-file (expand-file-name "demo-extra-pkg.el" other-dir)
            (insert "(define-package \"demo-extra\" \"1.0\" \"Other\" nil)\n"))
          (with-temp-file (expand-file-name "demo-extra-autoloads.el" other-dir)
            (insert "(defvar demo-extra-loaded t)\n"))
          (with-temp-file (expand-file-name "demo.el" checkout-dir)
            (insert ";;; demo.el --- Demo package -*- lexical-binding: t; -*-\n"
                    ";; Version: 0.1.0\n"
                    ";; Package-Requires: ((emacs \"29.1\"))\n"
                    ";;; Commentary:\n;; Demo.\n;;; Code:\n"
                    "(defvar demo-map (let ((m (make-sparse-keymap))) (define-key m \"P\" #'ignore) m))\n"
                    "(provide 'demo)\n"
                    ";;; demo.el ends here\n"))
          (with-temp-file (expand-file-name "test-demo.el" test-dir)
            (insert "(require 'ert)\n"
                    "(require 'demo)\n"
                    "(ert-deftest demo/keymap-and-sibling ()\n"
                    "  (should (eq (lookup-key demo-map \"P\") #'ignore))\n"
                    "  (should (bound-and-true-p demo-extra-loaded)))\n"))
          (let ((package-user-dir elpa-dir))
            (should (plist-get (elpaish-check-package
                                checkout-dir
                                :skip-checks '(checkdoc package-lint))
                               :passed))))
      (delete-directory root t))))

(provide 'test-elpaish-isolation)
;;; test-elpaish-isolation.el ends here
