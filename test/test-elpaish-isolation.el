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

(provide 'test-elpaish-isolation)
;;; test-elpaish-isolation.el ends here
