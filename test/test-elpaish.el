;;; test-elpaish.el --- ERT Tests for ELPAish package repository toolkit -*- lexical-binding: t; no-byte-compile: t; -*-

;; Author: tychoish
;; Keywords: test, elpa, package

;;; Code:

(require 'cl-lib)
(unless (macrop 'incf)
  (defmacro incf (place &optional delta)
    "Increment PLACE by DELTA (default 1)."
    (declare (debug (gv-place &optional form)))
    (if (and (symbolp place) (null delta))
        (list 'setq place (list '1+ place))
      (list 'cl-incf place delta))))

(unless (macrop 'decf)
  (defmacro decf (place &optional delta)
    "Decrement PLACE by DELTA (default 1)."
    (declare (debug (gv-place &optional form)))
    (if (and (symbolp place) (null delta))
        (list 'setq place (list '1- place))
      (list 'cl-decf place delta))))

(unless (macrop 'static-when)
  (defmacro static-when (condition &rest body)
    "A conditional compilation macro."
    (declare (indent 1) (debug t))
    (when (eval condition lexical-binding)
      (cons 'progn body))))

(require 'package)
(let ((ci-dir (expand-file-name "elpa-ci" default-directory)))
  (when (file-directory-p ci-dir)
    (setq package-user-dir ci-dir)
    (dolist (d (file-expand-wildcards (expand-file-name "*" ci-dir)))
      (when (file-directory-p d)
        (add-to-list 'load-path d)))))
(let* ((local-elpa (expand-file-name "elpa" default-directory))
       (ci-elpa (expand-file-name "elpa-ci" default-directory))
       (target-user-dir (cond
                         ((file-directory-p ci-elpa) ci-elpa)
                         ((file-directory-p local-elpa) local-elpa)
                         (t (and (boundp 'package-user-dir) package-user-dir))))
       (package-user-dir (or target-user-dir (expand-file-name "elpa" default-directory))))
  (package-initialize))
(let* ((this-dir (file-name-directory (or load-file-name buffer-file-name (expand-file-name "test/dummy" default-directory))))
       (root-dir (file-name-directory (directory-file-name this-dir)))
       (gen-dir (expand-file-name "../gen.el" root-dir))
       (logx-dir (expand-file-name "../logx" root-dir))
       (pkg-dir (expand-file-name "../pkg" this-dir)))
  (when (file-directory-p gen-dir)
    (setq load-path (cons (file-name-as-directory gen-dir) load-path)))
  (when (file-directory-p logx-dir)
    (setq load-path (cons (file-name-as-directory logx-dir) load-path)))
  (when (file-directory-p pkg-dir)
    (setq load-path (cons (file-name-as-directory pkg-dir) load-path))))
(require 'ert)
(require 'compat)
(require 'gen nil t)
(require 'logx)
(require 'elpaish)
(require 'elpaish-recipes)
(require 'elpaish-check)
(require 'elpaish-website)
(require 'elpaish-async)
(require 'elpaish-keyring)
(require 'elpaish-signing-keys)
(require 'url)

(defconst elpaish-test--packages-file
  (expand-file-name
   "packages.el"
   (file-name-directory
    (directory-file-name
     (file-name-directory (or load-file-name buffer-file-name default-directory)))))
  "Absolute path of the repository's packages.el, independent of the runner cwd.")

(defmacro elpaish-test-with-temp-env (&rest body)
  "Execute BODY within an isolated temporary registry, work, and output directory."
  `(let* ((temp-dir (make-temp-file "elpaish-test-" t))
          (elpaish-output-dir (expand-file-name "public/" temp-dir))
          (elpaish-work-dir (expand-file-name "repos/" temp-dir))
          (elpaish-release-mode 'all)
          (elpaish-base-url "https://example.com/elpaish/")
          (elpaish-default-branch "main")
          (elpaish-packages-file elpaish-test--packages-file)
          (elpaish-packages-files (list elpaish-test--packages-file))
          (elpaish-modus-theme 'modus-operandi)
          (orig-registry-snapshot (when (hash-table-p elpaish-registry)
                                    (copy-hash-table elpaish-registry)))
          (elpaish-registry (make-hash-table :test 'equal))
          (elpaish-sign-packages nil)
          (elpaish-run-preflight nil)
          (elpaish-gpg-key nil)
          (elpaish-gpg-passphrase "")
          (elpaish-timer nil)
          (elpaish-server-process nil)
          (elpaish--resolved-repo-path-cache (make-hash-table :test 'eq))
          (elpaish-check-buffer-name (format " *elpaish-test-check-%s*" (make-temp-name "")))
          (package-archives (copy-sequence package-archives))
          (package-quickstart-file (expand-file-name "package-quickstart.el" temp-dir))
          (package-check-signature nil)
          (logx-async-mode nil)
          (noninteractive t))
     (unwind-protect
         (progn ,@body)
      (when (elpaish-server-running-p)
        (elpaish-stop-server))
       (when (timerp elpaish-timer)
         (cancel-timer elpaish-timer))
       (when orig-registry-snapshot
         (setq elpaish-registry orig-registry-snapshot))
       (delete-directory temp-dir t))))
(defun elpaish-test-create-dummy-pkg (dir name version summary &optional reqs)
  "Create a dummy package file in DIR."
  (make-directory dir t)
  (let ((file (expand-file-name (concat name ".el") dir)))
    (with-temp-file file
      (insert (format ";;; %s.el --- %s -*- lexical-binding: t; -*-\n\n" name summary))
      (when version
        (insert ";; Version: " version "\n"))
      (insert (format ";; Package-Requires: %S\n" (or reqs '((emacs "24.1")))))
      (insert ";; Keywords: test, tools\n")
      (insert ";; URL: https://github.com/tychoish/" name "\n\n")
      (insert ";;; Commentary:\n;; Test commentary.\n\n;;; Code:\n\n")
      (insert "(provide '" name ")\n")
      (insert (format ";;; %s.el ends here\n" name)))))

;;; Tests

(ert-deftest elpaish-test-registration ()
  "Test package registration with symbol, string, and recipe attributes."
  (elpaish-test-with-temp-env
   (elpaish-register-package 'pkg-a "/path/to/a"
                                  :summary "Package A"
                                  :url "https://github.com/test/pkg-a"
                                  :keywords '("convenience"))
   (elpaish-register-package "pkg-b" "/path/to/b"
                                  :branch "develop"
                                  :files '("*.el" "src/*.el")
                                  :test-dir "test"
                                  :preflight-skip '(checkdoc))

   (let ((recipe-a (gethash "pkg-a" elpaish-registry))
         (recipe-b (gethash "pkg-b" elpaish-registry)))
     (should recipe-a)
     (should (equal (elpaish-recipe-name recipe-a) "pkg-a"))
     (should (equal (elpaish-recipe-branch recipe-a) "main"))
     (should (equal (elpaish-recipe-summary recipe-a) "Package A"))
     (should (equal (elpaish-recipe-keywords recipe-a) '("convenience")))

     (should recipe-b)
     (should (equal (elpaish-recipe-branch recipe-b) "develop"))
     (should (equal (elpaish-recipe-files recipe-b) '("*.el" "src/*.el")))
     (should (equal (elpaish-recipe-test-directory-path recipe-b) "test"))
     (should (equal (elpaish-recipe-preflight-skip recipe-b) '(checkdoc))))))

(ert-deftest elpaish-test-registration-remote-urls ()
  "Test package registration preserving remote Git URLs without local file expansion."
  (elpaish-test-with-temp-env
   (elpaish-register-package 'pkg-https "https://github.com/tychoish/elpaish.git")
   (elpaish-register-package 'pkg-http "http://example.com/repo.git")
   (elpaish-register-package 'pkg-ssh "git@github.com:tychoish/elpaish.git")
   (elpaish-register-package 'pkg-git "git://github.com/tychoish/elpaish.git")
   (elpaish-register-package 'pkg-local "relative/path/to/pkg")

   (let ((rec-https (gethash "pkg-https" elpaish-registry))
         (rec-http (gethash "pkg-http" elpaish-registry))
         (rec-ssh (gethash "pkg-ssh" elpaish-registry))
         (rec-git (gethash "pkg-git" elpaish-registry))
         (rec-local (gethash "pkg-local" elpaish-registry)))
     (should (equal (elpaish-recipe-repository-path rec-https) "https://github.com/tychoish/elpaish.git"))
     (should (equal (elpaish-recipe-repository-path rec-http) "http://example.com/repo.git"))
     (should (equal (elpaish-recipe-repository-path rec-ssh) "git@github.com:tychoish/elpaish.git"))
     (should (equal (elpaish-recipe-repository-path rec-git) "git://github.com/tychoish/elpaish.git"))
     (should (equal (elpaish-recipe-repository-path rec-local) (expand-file-name "relative/path/to/pkg"))))))

(ert-deftest elpaish-test-pure-date-version ()
  "Test pure UTC date versioning on elpaish snapshot track."
  (elpaish-test-with-temp-env
   (let ((pkg-dir (expand-file-name "date-pkg" temp-dir)))
     (elpaish-test-create-dummy-pkg pkg-dir "date-pkg" "0.1.0" "Date Test")
     (let ((ver (elpaish--get-snapshot-version pkg-dir)))
       (should (stringp ver))
       ;; Should match pure date format YYYYMMDD.HHMMSS (no header version prefix)
       (should (string-match-p "\\`[0-9]\\{8\\}\\.[0-9]\\{6\\}\\'" ver))
       (should (version-to-list ver))))))

(ert-deftest elpaish-test-stable-semver-tag-filtering ()
  "Test clean semver tag resolution and pre-release tag exclusion on elpaish-stable."
  ;; Test clean semver predicate
  (should (elpaish--stable-tag-p "v1.2.3"))
  (should (elpaish--stable-tag-p "1.0.0"))
  (should (elpaish--stable-tag-p "v2.1.0.4"))
  (should-not (elpaish--stable-tag-p "v1.2.0-rc1"))
  (should-not (elpaish--stable-tag-p "v2.0.0-beta.2"))
  (should-not (elpaish--stable-tag-p "v0.9.0-alpha"))
  (should-not (elpaish--stable-tag-p "v1.0.0-dev"))
  (should-not (elpaish--stable-tag-p "untagged-commit"))

  ;; Test clean semver string
  (should (equal (elpaish--clean-semver-string "v1.2.3") "1.2.3"))
  (should (equal (elpaish--clean-semver-string "1.2.3") "1.2.3")))

(ert-deftest elpaish-test-staging-version-derivation ()
  "Test pre-release tag normalization and git describe versioning on elpaish-staging."
  ;; Pre-release tags normalized for version-to-list
  (should (equal (elpaish--normalize-staging-version "v1.2.0-rc1") "1.2.0.rc1"))
  (should (equal (elpaish--normalize-staging-version "1.2.0-beta2") "1.2.0.beta2"))
  (should (equal (elpaish--normalize-staging-version "v2.0.0-pre1") "2.0.0.pre1"))
  ;; Ensure all normalized versions parse cleanly into version lists
  (should (version-to-list (elpaish--normalize-staging-version "v1.2.0-rc1")))
  (should (version-to-list (elpaish--normalize-staging-version "1.2.0-beta2")))
  (should (version-to-list (elpaish--normalize-staging-version "v2.0.0-pre1"))))

(ert-deftest elpaish-test-in-memory-version-injection ()
  "Test in-memory ;; Version: header injection without modifying source files."
  (with-temp-buffer
    (insert ";;; foo.el --- Test -*- lexical-binding: t; -*-\n\n;; Author: Test\n(provide 'foo)\n")
    (elpaish--inject-version-header "20260817.143022")
    (should (search-backward ";; Version: 20260817.143022" nil t)))
  (with-temp-buffer
    (insert ";;; foo.el --- Test -*- lexical-binding: t; -*-\n;; Version: 1.0.0\n;; Author: Test\n")
    (elpaish--inject-version-header "3.1.4")
    (should (search-backward ";; Version: 3.1.4" nil t))))

(ert-deftest elpaish-test-single-file-package-build ()
  "Test building single-file package on elpaish track."
  (elpaish-test-with-temp-env
   (let ((pkg-dir (expand-file-name "single-pkg" temp-dir)))
     (elpaish-test-create-dummy-pkg pkg-dir "single-pkg" "1.0.0" "Single File Test")
     (elpaish-register-package 'single-pkg pkg-dir)
     (let* ((recipe (gethash "single-pkg" elpaish-registry))
            (dest (elpaish-build-package recipe 'elpaish)))
       (should dest)
       (should (file-exists-p dest))
       (should (string-suffix-p ".el" dest))
       (should (elpaish-recipe-built-version-snapshot recipe))
       (with-temp-buffer
         (insert-file-contents dest)
         (should (search-forward ";; Version:" nil t)))))))

(ert-deftest elpaish-test-multi-file-tar-build ()
  "Test multi-file package tar packaging and <pkg>-pkg.el descriptor generation."
  (elpaish-test-with-temp-env
   (let ((pkg-dir (expand-file-name "multi-pkg" temp-dir)))
     (elpaish-test-create-dummy-pkg pkg-dir "multi-pkg" "1.0.0" "Multi File Test" '((emacs "28.1") (seq "2.0")))
     (with-temp-file (expand-file-name "multi-pkg-extra.el" pkg-dir)
       (insert ";;; multi-pkg-extra.el -*- lexical-binding: t; -*-\n(provide 'multi-pkg-extra)\n"))
     (elpaish-register-package 'multi-pkg pkg-dir
                                    :files '("*.el")
                                    :url "https://github.com/tychoish/multi-pkg"
                                    :keywords '("tools" "convenience"))
     (let* ((recipe (gethash "multi-pkg" elpaish-registry))
            (dest (elpaish-build-package recipe 'elpaish)))
       (should dest)
       (should (file-exists-p dest))
       (should (string-suffix-p ".tar" dest))
       (should (eq (elpaish-recipe-built-type recipe) 'tar))))))

(ert-deftest elpaish-test-archive-contents-generation ()
  "Test `archive-contents' generation across tracks."
  (elpaish-test-with-temp-env
   (let ((pkg1 (expand-file-name "pkg1" temp-dir))
         (pkg2 (expand-file-name "pkg2" temp-dir)))
     (elpaish-test-create-dummy-pkg pkg1 "pkg1" "1.0.0" "First Package")
     (elpaish-test-create-dummy-pkg pkg2 "pkg2" "2.0.0" "Second Package")
     (elpaish-register-package 'pkg1 pkg1)
     (elpaish-register-package 'pkg2 pkg2)

     (elpaish-build-package (gethash "pkg1" elpaish-registry) 'elpaish)
     (elpaish-build-package (gethash "pkg2" elpaish-registry) 'elpaish)

     (let ((ac-file (elpaish-generate-archive-contents 'elpaish)))
       (should (file-exists-p ac-file))
       (with-temp-buffer
         (insert-file-contents ac-file)
         (let ((data (read (current-buffer))))
           (should (eq (car data) 1))
           (should (assoc 'pkg1 (cdr data)))
           (should (assoc 'pkg2 (cdr data)))
           (let ((entry (cdr (assoc 'pkg1 (cdr data)))))
             (should (vectorp entry))
             ;; Entry: [VER REQS SUMMARY KIND EXTRAS]
             (should (listp (aref entry 0)))
             (should (stringp (aref entry 2)))
             (should (eq (aref entry 3) 'single)))))))))

(ert-deftest elpaish-test-html-indexes-and-landing-page ()
  "Test generation of track catalogs and top-level landing page."
  (elpaish-test-with-temp-env
   (let ((pkg-dir (expand-file-name "catalog-pkg" temp-dir)))
     (elpaish-test-create-dummy-pkg pkg-dir "catalog-pkg" "1.0.0" "Catalog Package")
     (elpaish-register-package 'catalog-pkg pkg-dir)
     (elpaish-build-package (gethash "catalog-pkg" elpaish-registry) 'elpaish)

     (elpaish-generate-stream-index 'elpaish)
     (elpaish-generate-top-index)

     (let ((stream-index (expand-file-name "snapshot/index.html" elpaish-output-dir))
           (about-page (expand-file-name "about.html" elpaish-output-dir))
           (top-index (expand-file-name "index.html" elpaish-output-dir)))
       (should (file-exists-p stream-index))
       (should (file-exists-p about-page))
       (should (file-exists-p top-index))
       (with-temp-buffer
         (insert-file-contents stream-index)
         (goto-char (point-min))
         (should (search-forward "catalog-pkg" nil t))
         (goto-char (point-min))
         (should (search-forward "ELPAish Repository — (snapshot)" nil t))
         (goto-char (point-min))
         (should (search-forward "Source Sans" nil t))
         (goto-char (point-min))
         (should (search-forward "Source Code Pro" nil t))
         (goto-char (point-min))
         (should (search-forward "max-width:1240px" nil t))
         (goto-char (point-min))
         (should (search-forward "font-size:20px" nil t))
         (goto-char (point-min))
         (should (search-forward "table-wrapper" nil t))
         (goto-char (point-min))
         (should (search-forward "SHA256 Checksum" nil t))
         (goto-char (point-min))
         (should (search-forward "pkg-name-cell" nil t)))
       (with-temp-buffer
         (insert-file-contents about-page)
         (goto-char (point-min))
         (should (search-forward "About ELPAish" nil t))
         (goto-char (point-min))
         (should (search-forward "Overview" nil t)))
       (with-temp-buffer
         (insert-file-contents top-index)
         (goto-char (point-min))
         (should (search-forward "Browse Snapshot Packages" nil t))
         (goto-char (point-min))
         (should (search-forward "Browse Stable Packages" nil t))
         (goto-char (point-min))
         (should (search-forward "Browse Staging Packages" nil t))
         (goto-char (point-min))
         (should (search-forward "Source Sans" nil t))
         (goto-char (point-min))
         (should (search-forward "max-width:1240px" nil t)))))))

(ert-deftest elpaish-test-modus-operandi-html-styling ()
  "Test Modus Operandi accessible color palette in generated HTML."
  (elpaish-test-with-temp-env
   (let ((pkg-dir (expand-file-name "annotated-completing-read" temp-dir)))
     (elpaish-test-create-dummy-pkg pkg-dir "annotated-completing-read" "1.0.0" "Long Package Name Test")
     (elpaish-register-package 'annotated-completing-read pkg-dir)
     (elpaish-build-package (gethash "annotated-completing-read" elpaish-registry) 'elpaish)
     (elpaish-generate-stream-index 'elpaish)
     (elpaish-generate-top-index)

     (let ((stream-index (expand-file-name "snapshot/index.html" elpaish-output-dir))
           (top-index (expand-file-name "index.html" elpaish-output-dir)))
       (with-temp-buffer
         (insert-file-contents stream-index)
         (goto-char (point-min))
         (should (search-forward (format "color:%s" (elpaish-css-color 'fg-link)) nil t))
         (goto-char (point-min))
         (should (search-forward "annotated-completing-read" nil t)))))))

(ert-deftest elpaish-test-build-all-streams ()
  "Test building all repository streams with `elpaish-build-all`."
  (elpaish-test-with-temp-env
   (let ((pkg-dir (expand-file-name "all-pkg" temp-dir)))
     (elpaish-test-create-dummy-pkg pkg-dir "all-pkg" "1.0.0" "All Stream Test")
     (elpaish-register-package 'all-pkg pkg-dir)

     (elpaish-build-all 'all)

     ;; Snapshot stream should exist
     (should (file-exists-p (expand-file-name "snapshot/archive-contents" elpaish-output-dir)))
     (should (file-exists-p (expand-file-name "snapshot/index.html" elpaish-output-dir)))
     ;; Staging stream should exist
     (should (file-exists-p (expand-file-name "staging/archive-contents" elpaish-output-dir)))
     (should (file-exists-p (expand-file-name "staging/index.html" elpaish-output-dir)))
     ;; Top index should exist
     (should (file-exists-p (expand-file-name "index.html" elpaish-output-dir)))
     (should (file-exists-p (expand-file-name "about.html" elpaish-output-dir))))))

(ert-deftest elpaish-test-preflight-gate-quarantine ()
  "Test that packages failing preflight validation are quarantined and omitted."
  (elpaish-test-with-temp-env
   (let ((pkg-dir (expand-file-name "broken-pkg" temp-dir))
         (elpaish-run-preflight t))
     (make-directory pkg-dir t)
     ;; Create package with unbalanced parentheses to trigger check-parens failure
     (with-temp-file (expand-file-name "broken-pkg.el" pkg-dir)
       (insert ";;; broken-pkg.el --- Broken -*- lexical-binding: t; -*-\n")
       (insert "(defun broken (x (missing-close-paren)\n")
       (insert "(provide 'broken-pkg)\n"))

     (elpaish-register-package 'broken-pkg pkg-dir)
     (let* ((recipe (gethash "broken-pkg" elpaish-registry))
            (built (elpaish-build-package recipe 'elpaish)))
       ;; Build should fail and return nil due to preflight quarantine
       (should-not built)
       (should-not (elpaish-recipe-built-version-snapshot recipe))))))
(ert-deftest elpaish-test-timer-controls ()
  "Test starting and stopping auto-build background timer."
  (elpaish-test-with-temp-env
   (unwind-protect
       (progn
         (elpaish-start-auto-build "3600")
         (should (timerp elpaish-timer))
         (elpaish-stop-auto-build)
         (should-not elpaish-timer)
         (elpaish-start-auto-build "5 mins" t)
         (should (timerp elpaish-timer))
         (elpaish-stop-auto-build))
     (elpaish-stop-auto-build))))

(ert-deftest elpaish-test-status-ui ()
  "Test status buffer creation and stream column population."
  (elpaish-test-with-temp-env
   (let ((pkg-dir (expand-file-name "ui-pkg" temp-dir)))
     (elpaish-test-create-dummy-pkg pkg-dir "ui-pkg" "0.5.0" "UI Test")
     (elpaish-register-package 'ui-pkg pkg-dir)

     (elpaish-status)
     (let ((buf (get-buffer "*elpaish-status*")))
       (should buf)
       (with-current-buffer buf
         (should (eq major-mode 'elpaish-status-mode))
         (should (search-forward "ui-pkg" nil t))))
     (when (get-buffer "*elpaish-status*")
       (kill-buffer "*elpaish-status*")))))

(ert-deftest elpaish-test-local-preview-server-and-install ()
  "Test local HTTP preview server, package-archives fetching, and installation."
  (elpaish-test-with-temp-env
   (let* ((pkg-dir (expand-file-name "preview-pkg" temp-dir))
          (test-port 18889))
     (elpaish-test-create-dummy-pkg pkg-dir "preview-pkg" "1.0.0" "Preview Server Test")
     (elpaish-register-package 'preview-pkg pkg-dir)
     (elpaish-build-all 'all)

     (unwind-protect
         (progn
           (elpaish-serve-local test-port elpaish-output-dir)
          (should (elpaish-server-running-p))

           ;; Verify HTTP request to preview server
           (let ((url-buf (url-retrieve-synchronously (format "http://127.0.0.1:%d/snapshot/archive-contents" test-port) t t 5)))
             (should url-buf)
             (with-current-buffer url-buf
               (goto-char (point-min))
               (should (search-forward "200 OK" nil t))
               (should (search-forward "preview-pkg" nil t))
               (kill-buffer url-buf))))
       (elpaish-stop-server)))))

(ert-deftest elpaish-test-gpg-signing-pipeline ()
  "Test GPG signing key/passphrase resolution and signature generation."
  (elpaish-test-with-temp-env
   (let ((elpaish-sign-packages t)
         (elpaish-gpg-key "TESTKEY123")
         (elpaish-gpg-passphrase "SECRET123"))
     (should (equal (elpaish--get-signing-key) "TESTKEY123"))
     (should (equal (elpaish--get-signing-passphrase) "SECRET123"))

     ;; Test environment variable overrides
     (setenv "ELPAISH_KEY_ID" "ENVKEY456")
     (setenv "ELPAISH_GPG_PASSPHRASE" "ENVPASS456")
     (setq elpaish-gpg-key nil
           elpaish-gpg-passphrase nil)
     (should (equal (elpaish--get-signing-key) "ENVKEY456"))
     (should (equal (elpaish--get-signing-passphrase) "ENVPASS456"))
     (setenv "ELPAISH_KEY_ID" nil)
     (setenv "ELPAISH_GPG_PASSPHRASE" nil)

     ;; Mock gpg CLI execution
     (let ((dummy-file (expand-file-name "test.el" temp-dir)))
       (with-temp-file dummy-file (insert "test"))
       (cl-letf (((symbol-function 'call-process-region)
                  (lambda (_start _end _program &optional _delete _destination _display &rest args)
                    (let ((out-file (cadr (member "--output" args))))
                      (when out-file
                        (with-temp-file out-file (insert "MOCK SIGNATURE"))))
                    0)))
         (elpaish--sign-file dummy-file)
         (should (file-exists-p (concat dummy-file ".sig"))))))))

(ert-deftest elpaish-test-key-rotation-and-revocation ()
  "Test GPG key rotation and emergency revocation publishing."
  (elpaish-test-with-temp-env
   (let ((gpg-bin (executable-find "gpg")))
     (if (not gpg-bin)
         (message "Skipping key rotation test: gpg not found in PATH")
       (cl-letf (((symbol-function 'call-process)
                  (lambda (_program &optional _infile _destination _display &rest args)
                    (when (member "--gen-revoke" args)
                      (let ((out-file (cadr (member "--output" args))))
                        (when out-file
                          (make-directory (file-name-directory out-file) t)
                          (with-temp-file out-file (insert "MOCK REV")))))
                    0))
                 ((symbol-function 'call-process-region) (lambda (&rest _) 0)))
         ;; Test rotation
         (elpaish-rotate-keys :master-key-id "MASTERKEY" :output-dir elpaish-output-dir)
         ;; Test revocation publishing
         (elpaish-revoke-key "MASTERKEY" elpaish-output-dir)
         (should (file-exists-p (expand-file-name "elpaish.rev.asc" elpaish-output-dir))))))))
(ert-deftest elpaish-test-empty-revocation-file-export ()
  "Test that an empty elpaish.rev.asc file is created if no revocation cert exists."
  (elpaish-test-with-temp-env
   (let ((rev-file (expand-file-name "elpaish.rev.asc" elpaish-output-dir)))
     (should-not (file-exists-p rev-file))
     (elpaish-export-keyring elpaish-output-dir)
     (should (file-exists-p rev-file))
     (should (zerop (file-attribute-size (file-attributes rev-file)))))))

(ert-deftest elpaish-test-gpg-signing-envvar-testing-value ()
  "Test handling ELPAISH_SIGNING_KEY set to dummy __testing_value from pages.yml."
  (elpaish-test-with-temp-env
   (let ((orig-key (getenv "ELPAISH_SIGNING_KEY"))
         (orig-gpg-key elpaish-gpg-key))
     (unwind-protect
         (progn
           (setenv "ELPAISH_SIGNING_KEY" "__testing_value")
           (setq elpaish-gpg-key nil)

           ;; Should not treat __testing_value as a key ID
           (should-not (equal (elpaish--get-signing-key) "__testing_value"))

           ;; Initializing from dummy env var should handle invalid armor gracefully
           (let ((res (elpaish-init-signing-from-env)))
             (should (or (null res) (stringp res)))))
       (setenv "ELPAISH_SIGNING_KEY" orig-key)
       (setq elpaish-gpg-key orig-gpg-key)))))

(ert-deftest elpaish-test-ci-workflow-env-signing-key ()
  "Verify reading and handling ELPAISH_SIGNING_KEY directly from workflow environment."
  (let ((key-env (getenv "ELPAISH_SIGNING_KEY")))
    (if (equal key-env "__testing_value")
        (progn
          (should (equal (getenv "ELPAISH_SIGNING_KEY") "__testing_value"))
          (should-not (equal (elpaish--get-signing-key) "__testing_value"))
          (let ((res (elpaish-init-signing-from-env)))
            (should (or (null res) (stringp res)))))
      ;; In local environments where the CI envvar isn't set, verify simulated state
      (elpaish-test-with-temp-env
       (let ((orig (getenv "ELPAISH_SIGNING_KEY")))
         (unwind-protect
             (progn
               (setenv "ELPAISH_SIGNING_KEY" "__testing_value")
               (should (equal (getenv "ELPAISH_SIGNING_KEY") "__testing_value"))
               (should-not (equal (elpaish--get-signing-key) "__testing_value"))
               (let ((res (elpaish-init-signing-from-env)))
                 (should (or (null res) (stringp res)))))
           (setenv "ELPAISH_SIGNING_KEY" orig)))))))
(ert-deftest elpaish-test-gpg-signing-envvar-real-key ()
  "Test complete GPG signing workflow using ELPAISH_SIGNING_KEY armored key environment variable."
  (elpaish-test-with-temp-env
   (let ((dummy-armor "-----BEGIN PGP PRIVATE KEY BLOCK-----\nVersion: Test\n\nmQGNBF...\n-----END PGP PRIVATE KEY BLOCK-----\n")
         (orig-armor (getenv "ELPAISH_SIGNING_KEY"))
         (orig-pass (getenv "ELPAISH_GPG_PASSPHRASE")))
     (unwind-protect
         (progn
           (setenv "ELPAISH_SIGNING_KEY" dummy-armor)
           (setenv "ELPAISH_GPG_PASSPHRASE" "test-passphrase")
           (setq elpaish-sign-packages nil
                 elpaish-gpg-key nil)

           ;; Mock gpg import and key detection
           (cl-letf (((symbol-function 'call-process-region)
                      (lambda (_start _end _program &optional _delete _destination _display &rest args)
                        (let ((out-file (cadr (member "--output" args))))
                          (when out-file
                            (with-temp-file out-file (insert "MOCK SIGNATURE"))))
                        0))
                     ((symbol-function 'elpaish--detect-secret-key-id)
                      (lambda () "MOCK_KEY_FPR_12345")))

             (elpaish-init-signing-from-env)
             (should elpaish-sign-packages)
             (should (equal elpaish-gpg-key "MOCK_KEY_FPR_12345"))
             (should (equal elpaish-gpg-passphrase "test-passphrase"))

             ;; Build package and archive-contents
             (let ((pkg-dir (expand-file-name "env-signed-pkg" temp-dir)))
               (elpaish-test-create-dummy-pkg pkg-dir "env-signed-pkg" "1.0.0" "Env Signed Test")
               (elpaish-register-package 'env-signed-pkg pkg-dir)
               (let ((dest (elpaish-build-package (gethash "env-signed-pkg" elpaish-registry) 'elpaish)))
                 (should dest)
                 (should (file-exists-p (concat dest ".sig")))
                 (let ((ac-file (elpaish-generate-archive-contents 'elpaish)))
                   (should (file-exists-p (concat ac-file ".sig"))))))))
       (setenv "ELPAISH_SIGNING_KEY" orig-armor)
       (setenv "ELPAISH_GPG_PASSPHRASE" orig-pass)))))

(ert-deftest elpaish-test-headless-encrypted-key-signing ()
  "Test headless non-interactive signing with a passphrase-protected encrypted key."
  (elpaish-test-with-temp-env
   (let ((dummy-file (expand-file-name "headless-payload.txt" temp-dir))
         (captured-stdin nil)
         (captured-args nil))
     (with-temp-file dummy-file (insert "headless encrypted payload content"))
     (cl-letf (((symbol-function 'call-process-region)
                (lambda (start end _program &optional _delete _destination _display &rest args)
                  (setq captured-stdin (buffer-substring-no-properties start end))
                  (setq captured-args args)
                  (let ((out-file (cadr (member "--output" args))))
                    (when out-file
                      (with-temp-file out-file (insert "MOCK HEADLESS SIGNATURE"))))
                  0)))
       (let ((sig (elpaish-sign-file-headless dummy-file :key-id "ENCRYPTED_KEY_ID" :passphrase "mysecretpass")))
         (should sig)
         (should (file-exists-p sig))
         ;; Verify passphrase was piped over stdin non-interactively
         (should (string-match-p "mysecretpass" captured-stdin))
         ;; Verify CLI args enforce batch loopback mode
         (should (member "--batch" captured-args))
         (should (member "--pinentry-mode" captured-args))
         (should (member "loopback" captured-args))
         (should (member "--passphrase-fd" captured-args))
         (should (member "0" captured-args))
         (should (member "ENCRYPTED_KEY_ID" captured-args)))))))

(ert-deftest elpaish-test-preflight-skip-options ()
  "Test preflight gate skipping specific checks and skipping all."
  (elpaish-test-with-temp-env
   (let ((pkg-dir (expand-file-name "skip-pkg" temp-dir)))
     (elpaish-test-create-dummy-pkg pkg-dir "skip-pkg" "1.0.0" "Skip Test")
     ;; Add invalid docstring to trigger checkdoc warning
     (with-temp-buffer
       (insert ";;; skip-pkg.el --- invalid checkdoc -*- lexical-binding: t; -*-\n\n(defun skip-pkg-foo ()\n  \"Missing period in docstring\"\n  nil)\n\n(provide 'skip-pkg)\n;;; skip-pkg.el ends here\n")
       (write-region (point-min) (point-max) (expand-file-name "skip-pkg.el" pkg-dir)))

     ;; Test skipping checkdoc & package-lint explicitly
     (let ((res (elpaish-check-package pkg-dir :skip-checks '(checkdoc package-lint))))
       (should (plist-get res :passed)))

     ;; Test skipping all checks
     ;; Test skipping all checks
     (let ((res (elpaish-check-package pkg-dir :skip-checks t)))
       (should (plist-get res :passed)))

     ;; Test registered package with :preflight-skip t
     (let ((elpaish-registry (make-hash-table :test 'equal)))
       (elpaish-register-package "skip-pkg" pkg-dir :preflight-skip t)
       (let ((rec (gethash "skip-pkg" elpaish-registry)))
         (should (eq (elpaish-recipe-preflight-skip rec) t))
         (should (elpaish-preflight-package rec))
         (should (plist-get (elpaish-check-package pkg-dir) :passed)))))))
(ert-deftest elpaish-test-preflight-sibling-dependency-resolution ()
  "Test preflight handles optional sibling requires whose dependencies must be installed."
  (elpaish-test-with-temp-env
   (let ((pkg-a-dir (expand-file-name "pkg-a" temp-dir))
         (pkg-b-dir (expand-file-name "pkg-b" temp-dir))
         (elpa-dir (expand-file-name "elpa-mock" temp-dir))
         (installed-pkgs nil)
         (elpaish-run-preflight t))
     (make-directory pkg-a-dir t)
     (make-directory pkg-b-dir t)
     (make-directory elpa-dir t)
     ;; Create pkg-a which optionally requires pkg-b
     (with-temp-file (expand-file-name "pkg-a.el" pkg-a-dir)
       (insert ";;; pkg-a.el --- Pkg A -*- lexical-binding: t; -*-\n")
       (insert ";;; Version: 1.0.0\n")
       (insert ";;; URL: https://example.com/pkg-a\n")
       (insert ";;; Commentary:\n;; Pkg A commentary.\n")
       (insert ";;; Code:\n")
       (insert "(require 'pkg-b nil t)\n")
       (insert "(defun pkg-a-fn () t)\n")
       (insert "(provide 'pkg-a)\n")
       (insert ";;; pkg-a.el ends here\n"))

     ;; Create pkg-b which requires external agent-shell
     (with-temp-file (expand-file-name "pkg-b.el" pkg-b-dir)
       (insert ";;; pkg-b.el --- Pkg B -*- lexical-binding: t; -*-\n")
       (insert ";;; Version: 1.0.0\n")
       (insert ";;; URL: https://example.com/pkg-b\n")
       (insert ";;; Package-Requires: ((agent-shell \"1.0\"))\n")
       (insert ";;; Commentary:\n;; Pkg B commentary.\n")
       (insert ";;; Code:\n")
       (insert "(require 'agent-shell)\n")
       (insert "(defun pkg-b-fn () t)\n")
       (insert "(provide 'pkg-b)\n")
       (insert ";;; pkg-b.el ends here\n"))

     (let ((recipe-a (elpaish-register-package 'pkg-a pkg-a-dir)))
       (elpaish-register-package 'pkg-b pkg-b-dir :requires '((agent-shell "1.0")))

       (cl-letf (((symbol-function 'package-installed-p)
                  (lambda (p &rest _) (member p installed-pkgs)))
                 ((symbol-function 'package-refresh-contents) #'ignore)
                 ((symbol-function 'package-initialize) #'ignore)
                 ((symbol-function 'package-install)
                  (lambda (p &rest _)
                    (push p installed-pkgs)
                    ;; Create mock installed package directory in package-user-dir
                    (let ((dep-dir (expand-file-name (format "%s-1.0" p) elpa-dir)))
                      (make-directory dep-dir t)
                      (with-temp-file (expand-file-name (format "%s.el" p) dep-dir)
                        (insert (format ";;; %s.el --- Mock -*- lexical-binding: t; -*-\n(provide '%s)\n" p p)))))))
         (let ((package-user-dir elpa-dir))
           ;; Preflight pkg-a. It should ensure dependencies for all registered packages (including pkg-b -> agent-shell).
           (should (elpaish-preflight-package recipe-a))
           (should (member 'agent-shell installed-pkgs))))))))
(ert-deftest elpaish-test-staging-version-edge-cases ()
  "Test edge cases in version normalization and staging version derivation."
  (should (equal (elpaish--normalize-staging-version "v1.2.0-4-gabcdef") "1.2.0.4"))
  (should (equal (elpaish--normalize-staging-version "1.2.0-rc.1") "1.2.0.rc1"))
  (should (version-to-list (elpaish--normalize-staging-version "v1.2.0-4-gabcdef")))
  (should (version-to-list (elpaish--normalize-staging-version "1.2.0-rc.1"))))

(ert-deftest elpaish-test-http-server-edge-cases ()
  "Test HTTP preview server MIME types and 404/400/HEAD responses."
  (should (equal (elpaish--http-mime-type "foo.sig") "application/pgp-signature"))
  (should (equal (elpaish--http-mime-type "foo.asc") "application/pgp-keys"))
  (should (equal (elpaish--http-mime-type "foo.gpg") "application/pgp-keys"))
  (should (equal (elpaish--http-mime-type "foo.tar") "application/x-tar"))
  (should (equal (elpaish--http-mime-type "foo.html") "text/html; charset=utf-8"))

  (elpaish-test-with-temp-env
   (let ((doc-root temp-dir)
         (test-port (+ 18000 (random 2000))))
     (with-temp-file (expand-file-name "test.html" doc-root) (insert "<h1>Hello</h1>"))

     ;; 200 OK
     (let ((res (elpaish--handle-http-request "GET /test.html HTTP/1.1\r\n" doc-root)))
       (should (string-prefix-p "HTTP/1.1 200 OK" (car res)))
       (should (equal (cdr res) "<h1>Hello</h1>")))

     ;; HEAD request (200 OK headers, empty body)
     (let ((res (elpaish--handle-http-request "HEAD /test.html HTTP/1.1\r\n" doc-root)))
       (should (string-prefix-p "HTTP/1.1 200 OK" (car res)))
       (should (equal (cdr res) "")))

     ;; 404 Not Found
     (let ((res (elpaish--handle-http-request "GET /nonexistent.el HTTP/1.1\r\n" doc-root)))
       (should (string-prefix-p "HTTP/1.1 404 Not Found" (car res))))

     ;; 400 Bad Request
     (let ((res (elpaish--handle-http-request "POST /test.html HTTP/1.1\r\n" doc-root)))
       (should (string-prefix-p "HTTP/1.1 400 Bad Request" (car res))))

     ;; Live HTTP server tests via web-server
     (unwind-protect
         (progn
           (elpaish-serve-local test-port doc-root)
           (should (elpaish-server-running-p))

           ;; Live GET 200 OK
           (let ((url-buf (url-retrieve-synchronously (format "http://127.0.0.1:%d/test.html" test-port) t t 5)))
             (should url-buf)
             (with-current-buffer url-buf
               (goto-char (point-min))
               (should (search-forward "200 OK" nil t))
               (should (search-forward "<h1>Hello</h1>" nil t))
               (kill-buffer url-buf)))

           ;; Live HEAD 200 OK
           (let ((url-request-method "HEAD"))
             (let ((url-buf (url-retrieve-synchronously (format "http://127.0.0.1:%d/test.html" test-port) t t 5)))
               (should url-buf)
               (with-current-buffer url-buf
                 (goto-char (point-min))
                 (should (search-forward "200 OK" nil t))
                 (kill-buffer url-buf))))

           ;; Live GET 404
           (let ((url-buf (url-retrieve-synchronously (format "http://127.0.0.1:%d/nonexistent.el" test-port) t t 5)))
             (should url-buf)
             (with-current-buffer url-buf
               (goto-char (point-min))
               (should (search-forward "404 Not Found" nil t))
               (kill-buffer url-buf))))
       (elpaish-stop-server)))))

(ert-deftest elpaish-test-stable-stream-omission ()
  "Test omitting packages without clean semver tag from stable stream."
  (elpaish-test-with-temp-env
   (let ((pkg-dir (expand-file-name "untagged-pkg" temp-dir)))
     (elpaish-test-create-dummy-pkg pkg-dir "untagged-pkg" "1.0.0" "Untagged Test")
     (let ((recipe (elpaish-register-package 'untagged-pkg pkg-dir)))
       ;; No clean semver git tag present
       (should-not (elpaish-derive-version recipe 'stable))
       (should-not (elpaish-build-package recipe 'stable))
       (let ((ac-file (elpaish-generate-archive-contents 'stable)))
         (with-temp-buffer
           (insert-file-contents ac-file)
           (let ((data (read (current-buffer))))
             (should-not (assoc 'untagged-pkg (cdr data))))))))))
(ert-deftest elpaish-test-pkg-descriptor-generation ()
  "Test multi-file file collection and <pkg>-pkg.el descriptor generation."
  (elpaish-test-with-temp-env
   (let ((pkg-dir (expand-file-name "desc-pkg" temp-dir)))
     (make-directory pkg-dir t)
     (with-temp-file (expand-file-name "desc-pkg.el" pkg-dir) (insert ";;; desc-pkg.el -- Desc -*- lexical-binding: t -*-"))
     (with-temp-file (expand-file-name "desc-pkg-aux.el" pkg-dir) (insert ";;; desc-pkg-aux.el -- Aux -*- lexical-binding: t -*-"))
     (with-temp-file (expand-file-name "desc-pkg-tests.el" pkg-dir) (insert ";;; desc-pkg-tests.el -- Test -*- lexical-binding: t -*-"))

     ;; Verify file collection excludes test file
     (let ((files (elpaish--collect-files pkg-dir '("*.el") "desc-pkg")))
       (should (member "desc-pkg.el" files))
       (should (member "desc-pkg-aux.el" files))
       (should-not (member "desc-pkg-tests.el" files)))

     ;; Verify descriptor generation
     (let ((dest (expand-file-name "desc-pkg-pkg.el" temp-dir)))
       (elpaish--generate-pkg-file dest "desc-pkg"
                                   :version "1.2.3" :summary "Desc Summary"
                                   :reqs '((emacs "27.1")) :url "https://example.com" :keywords '("tools"))
       (should (file-exists-p dest))
       (with-temp-buffer
         (insert-file-contents dest)
         (should (search-forward "define-package" nil t))
         (should (search-forward "desc-pkg" nil t))
         (should (search-forward "1.2.3" nil t)))))))

(ert-deftest elpaish-test-packages-file-loading ()
  "Test external packages.el definitions loading into elpaish-registry."
  (elpaish-test-with-temp-env
   (let ((pkg-file (expand-file-name "packages.el" temp-dir)))
     (with-temp-file pkg-file
       (insert "(elpaish-register-package 'ext-pkg-1 \"/dummy/1\" :summary \"External 1\")\n")
       (insert "(elpaish-register-package 'ext-pkg-2 \"/dummy/2\" :summary \"External 2\")\n"))

     (let ((count (elpaish-load-packages pkg-file)))
       (should (>= count 2))
       (should (gethash "ext-pkg-1" elpaish-registry))
       (should (gethash "ext-pkg-2" elpaish-registry))
       (should (equal (elpaish-recipe-summary (gethash "ext-pkg-1" elpaish-registry)) "External 1"))))))

(ert-deftest elpaish-test-snapshot-rebuild-always-runs ()
  "Test that snapshot builds always regenerate the artifact, even with an
unchanged commit, while the derived version string stays pinned to the
source's last commit time rather than the time of the build."
  (elpaish-test-with-temp-env
   (let ((pkg-dir (expand-file-name "rebuild-pkg" temp-dir)))
     (elpaish-test-create-dummy-pkg pkg-dir "rebuild-pkg" "1.0.0" "Rebuild Test")
     (elpaish-register-package 'rebuild-pkg pkg-dir)

     ;; Mock git commands to simulate a clean repository with commit hash "abc1234"
     (cl-letf (((symbol-function 'elpaish--git-string)
                (lambda (_dir cmd &rest args)
                  (cond
                   ((equal cmd "rev-parse") "abc1234567890abcdef")
                   ((and (equal cmd "log") (member "-1" args))
                    (if (member "--format=%ct" args)
                        "1700000000"
                      "abc1234567890abcdef"))
                   (t nil))))
               ((symbol-function 'file-directory-p)
                (lambda (path)
                  (or (string-suffix-p ".git" path)
                      (funcall #'file-exists-p path)))))

       ;; 1. First build
       (let* ((recipe (gethash "rebuild-pkg" elpaish-registry))
              (dest1 (elpaish-build-package recipe 'elpaish))
              (ver1 (elpaish-recipe-built-version-snapshot recipe)))
         (should (file-exists-p dest1))
         (should ver1)

         ;; Generate archive-contents
         (elpaish-generate-archive-contents 'elpaish)

         ;; Change the implementation's own packaging output without touching the
         ;; source commit: rebuilding must reflect the change instead of reusing
         ;; the prior artifact, while the version string (tied to commit time)
         ;; stays exactly the same.
         (with-temp-file (expand-file-name "rebuild-pkg.el" pkg-dir)
           (insert ";;; rebuild-pkg.el --- Rebuild Test -*- lexical-binding: t; -*-\n"
                   ";; Version: 1.0.0\n"
                   ";;; Commentary:\n;;; Code:\n"
                   "(defvar rebuild-pkg-marker t)\n"
                   ";;; rebuild-pkg.el ends here\n"))

         (let ((dest2 (elpaish-build-package recipe 'elpaish))
               (ver2 (elpaish-recipe-built-version-snapshot recipe)))
           (should (equal ver1 ver2))
           (with-temp-buffer
             (insert-file-contents dest2)
             (should (string-match-p "rebuild-pkg-marker" (buffer-string))))))))))

(ert-deftest elpaish-test-css-render ()
  "Test CSS sexp stylesheet rendering."
  (should (equal (elpaish-css-render '((body (color . "#fff") (margin . "0"))))
                 "body{color:#fff;margin:0;}"))
  (should (equal (elpaish-css-render '((".card" (border . "1px solid red"))))
                 ".card{border:1px solid red;}"))
  (should (equal (elpaish-css-render nil) ""))
  ;; Both generated stylesheets should render non-empty CSS referencing shared design tokens
  (let ((stream-css (elpaish-css-render (elpaish-css-stream-index-stylesheet)))
        (top-css (elpaish-css-render (elpaish-css-top-index-stylesheet))))
    (should (string-match-p (regexp-quote (elpaish-css-color 'fg-link)) stream-css))
    (should (string-match-p (regexp-quote (elpaish-css-color 'fg-link)) top-css))
    (should (string-match-p (regexp-quote elpaish-css-font-mono) stream-css))
    (should (string-match-p "\\.pkg-name-cell{" stream-css))
    (should (string-match-p "\\.btn{" top-css))))

(ert-deftest elpaish-test-website-stream-label-and-url ()
  "Test stream label and catalog URL formatting for generated pages."
  (should (equal (elpaish-website--stream-label 'snapshot) "snapshot"))
  (should (equal (elpaish-website--stream-label 'stable) "stable"))
  (should (equal (elpaish-website--stream-label 'staging) "staging"))
  (let ((elpaish-base-url "https://example.com/archive/"))
    (should (equal (elpaish-website--stream-url 'snapshot) "https://example.com/archive/snapshot/"))
    (should (equal (elpaish-website--stream-url 'stable) "https://example.com/archive/stable/"))
    (should (equal (elpaish-website--stream-url 'staging) "https://example.com/archive/staging/"))))

(ert-deftest elpaish-test-canonical-stream-aliases ()
  "Test stream alias normalization, including symbols not covered by the default cases."
  (should (eq (elpaish-canonical-stream 'snapshot) 'snapshot))
  (should (eq (elpaish-canonical-stream 'elpaish) 'snapshot))
  (should (eq (elpaish-canonical-stream 'unstable) 'snapshot))
  (should (eq (elpaish-canonical-stream 'stable) 'stable))
  (should (eq (elpaish-canonical-stream 'elpaish-stable) 'stable))
  (should (eq (elpaish-canonical-stream 'pre) 'staging))
  (should (eq (elpaish-canonical-stream 'staging) 'staging))
  (should (eq (elpaish-canonical-stream 'elpaish-staging) 'staging))
  (should (eq (elpaish-canonical-stream 'all) 'all))
  (should (eq (elpaish-canonical-stream 'some-unknown-symbol) 'snapshot)))

(ert-deftest elpaish-test-stream-dir-resolution ()
  "Test stream directory path resolution under a root directory."
  (let ((root "/tmp/elpaish-root/"))
    (should (equal (elpaish-stream-dir 'snapshot root) (expand-file-name "snapshot" root)))
    (should (equal (elpaish-stream-dir 'elpaish root) (expand-file-name "snapshot" root)))
    (should (equal (elpaish-stream-dir 'stable root) (expand-file-name "stable" root)))
    (should (equal (elpaish-stream-dir 'staging root) (expand-file-name "staging" root)))
    (should (equal (elpaish-stream-dir 'all root) (file-name-as-directory root)))))

(ert-deftest elpaish-test-css-color-error-handling ()
  "Test that `elpaish-css-color' signals an error when given an invalid color."
  (should (stringp (elpaish-css-color 'fg-main)))
  (should-error (elpaish-css-color 'nonexistent-palette-key)))
(ert-deftest elpaish-test-recipe-version-for-stream-setf ()
  "Test the generalized-variable setter for per-stream built versions."
  (elpaish-test-with-temp-env
   (let ((recipe (elpaish-register-package 'setf-pkg "/tmp/setf-pkg")))
     (setf (elpaish-recipe-version-for-stream recipe 'snapshot) "1.0.0")
     (setf (elpaish-recipe-version-for-stream recipe 'stable) "1.0.0")
     (setf (elpaish-recipe-version-for-stream recipe 'staging) "1.0.0.rc1")
     (should (equal (elpaish-recipe-built-version-snapshot recipe) "1.0.0"))
     (should (equal (elpaish-recipe-built-version-stable recipe) "1.0.0"))
     (should (equal (elpaish-recipe-built-version-staging recipe) "1.0.0.rc1"))
     (should (equal (elpaish-recipe-version-for-stream recipe 'snapshot) "1.0.0")))))
(ert-deftest elpaish-test-register-package-default-branch-customization ()
  "Test that omitting :branch honors `elpaish-default-branch' rather than a hardcoded literal."
  (elpaish-test-with-temp-env
   (let ((elpaish-default-branch "develop"))
     (let ((recipe (elpaish-register-package 'branch-pkg "/tmp/branch-pkg")))
       (should (equal (elpaish-recipe-branch recipe) "develop"))))))

(ert-deftest elpaish-test-monorepo-discovery ()
  "Test monorepo subpackage discovery and registration."
  (elpaish-test-with-temp-env
   (let ((root (expand-file-name "monorepo" temp-dir)))
     (elpaish-test-create-dummy-pkg (expand-file-name "pkg-one" root) "pkg-one" "1.0.0" "Pkg One")
     (elpaish-test-create-dummy-pkg (expand-file-name "pkg-two" root) "pkg-two" "1.0.0" "Pkg Two")
     ;; A subdirectory without a recognizable package header comment is ignored
     (make-directory (expand-file-name "not-a-package" root) t)
     (with-temp-file (expand-file-name "not-a-package.el" (expand-file-name "not-a-package" root))
       (insert ";; just a scratch file, no package header\n"))
     (let ((candidates (elpaish-discover-recipes root)))
       (should (= (length candidates) 2))
       (should (gethash "pkg-one" elpaish-registry))
       (should (gethash "pkg-two" elpaish-registry))
       (should-not (gethash "not-a-package" elpaish-registry))
       (should (equal (elpaish-recipe-source-directory-path (gethash "pkg-one" elpaish-registry)) "pkg-one"))))))

(ert-deftest elpaish-test-recipe-path-local-and-remote-fallback ()
  "Test local checkout search, remote URL fallback, and 1-argument URL derivation."
  (should (equal (elpaish-recipe-name-from-url "https://github.com/nailuoGG/ollama.el.git") "ollama"))
  (should (equal (elpaish-recipe-name-from-url "https://github.com/zackattackz/agent-shell-notifications.git") "agent-shell-notifications"))
  (should (equal (elpaish-recipe-name-from-url "https://github.com/tychoish/xtdlib.el") "xtdlib"))
  (elpaish-test-with-temp-env
   (let* ((search-root (expand-file-name "search-root" temp-dir))
          (elpaish-recipe-local-search-dirs (list search-root)))
     (make-directory (expand-file-name "found-pkg" search-root) t)
     (should (equal (elpaish-recipe-path "found-pkg" "https://example.com/found-pkg.git")
                    (expand-file-name "found-pkg" search-root)))
     (should (equal (elpaish-recipe-path "missing-pkg" "https://example.com/missing-pkg.git")
                    "https://example.com/missing-pkg.git"))
     (should (equal (elpaish-recipe-path "https://example.com/found-pkg.git")
                    (expand-file-name "found-pkg" search-root)))
     (should (equal (elpaish-recipe-path "https://example.com/missing-pkg.git")
                    "https://example.com/missing-pkg.git")))))

(ert-deftest elpaish-test-external-package-flag-and-website ()
  "Test :external and :mirror flag on package registration and website rendering."
  (elpaish-test-with-temp-env
   (let ((pkg-dir (expand-file-name "ext-pkg" temp-dir)))
     (elpaish-test-create-dummy-pkg pkg-dir "ext-pkg" "1.0.0" "External Package Test")
     (elpaish-register-package 'ext-pkg pkg-dir :external t)
     (let ((recipe (gethash "ext-pkg" elpaish-registry)))
       (should (elpaish-recipe-external-p recipe))
       (should (equal (elpaish-recipe-origin-label recipe) "mirror"))
       (elpaish-build-package recipe 'snapshot)
       (elpaish-generate-stream-index 'snapshot)
       (let ((index-file (expand-file-name "snapshot/index.html" elpaish-output-dir)))
         (with-temp-buffer
           (insert-file-contents index-file)
           (goto-char (point-min))
           (should (search-forward "pkg-mirror-tag" nil t))
           (goto-char (point-min))
           (should (search-forward "pkg-external-tag" nil t))
           (goto-char (point-min))
           (should (search-forward "Mirror package" nil t))))))))

(ert-deftest elpaish-test-ollama-package-registration-and-build ()
  "Test that the registered ollama package recipe builds locally."
  (elpaish-test-with-temp-env
   (elpaish-load-packages)
   (let ((recipe (gethash "ollama" elpaish-registry)))
     (should recipe)
     (should (elpaish-recipe-fork-p recipe))
     (let ((built (elpaish-build-package recipe 'snapshot)))
       (should built)
       (should (file-exists-p built))
       (should (string-suffix-p ".tar" built))))))

(ert-deftest elpaish-test-dependency-fallback-without-archives ()
  "Recognize known external dependencies without local package data."
  (let ((elpaish-registry (make-hash-table :test 'equal))
        (package-archive-contents nil))
    (cl-letf (((symbol-function 'package-built-in-p) (lambda (&rest _) nil))
              ((symbol-function 'package-installed-p) (lambda (&rest _) nil))
              ((symbol-function 'locate-library) (lambda (&rest _) nil)))
      (should (elpaish-dependency-valid-p 'marginalia))
      (should-not (elpaish-dependency-valid-p 'unregistered-fake-dependency-xyz)))))

(ert-deftest elpaish-test-package-dependency-validation ()
  "Test validation of package dependencies (builtin, MELPA, ELPAish, or self-provided)."
  (elpaish-test-with-temp-env
   (elpaish-load-packages)
   ;; All packages in packages.el should pass dependency validation
   (should-not (elpaish-validate-all-dependencies))
   ;; Builtin dependency check
   (should (elpaish-dependency-valid-p 'emacs))
   (should (elpaish-dependency-valid-p 'json))
   ;; Self-provided internal feature check for multi-file package
   (let ((recipe (gethash "ollama" elpaish-registry)))
     (should (memq 'ollama-api (elpaish--recipe-provided-features recipe)))
     (should-not (elpaish-check-recipe-dependencies recipe)))
   ;; MELPA dependency check
   (should (elpaish-dependency-valid-p 'request))
   (should (elpaish-dependency-valid-p 'magit))
   ;; Invalid dependency check
   (should-not (elpaish-dependency-valid-p 'unregistered-fake-dependency-xyz))
   ;; Recipe with invalid dependency
   (elpaish-register-package 'bad-dep-pkg "/tmp" :requires '(unregistered-fake-dependency-xyz))
   (should (equal (elpaish-check-recipe-dependencies 'bad-dep-pkg)
                  '(unregistered-fake-dependency-xyz)))))

(ert-deftest elpaish-test-check-recipe-dependencies-skips-disabled-remote-clone ()
  "Test `elpaish-check-recipe-dependencies' does not clone disabled remotes."
  (elpaish-test-with-temp-env
   (let ((disabled-local (expand-file-name "disabled-local" temp-dir)))
     (elpaish-test-create-dummy-pkg
      disabled-local "disabled-local" "1.0.0" "Disabled Local"
      '((unregistered-fake-dependency-xyz "1.0")))
     (elpaish-register-package 'disabled-remote "https://invalid.example.invalid/missing.git"
                               :disabled t)
     (elpaish-register-package 'disabled-bad-dep "https://invalid.example.invalid/missing2.git"
                               :disabled t
                               :requires '(unregistered-fake-dependency-xyz))
     (elpaish-register-package 'disabled-local disabled-local :disabled t)
     (cl-letf (((symbol-function 'elpaish--resolve-repo-path)
                (lambda (rec)
                  (if (equal (elpaish-recipe-name rec) "disabled-local")
                      disabled-local
                    (error "Unexpected remote clone for %s" (elpaish-recipe-name rec))))))
       (should-not (elpaish-check-recipe-dependencies 'disabled-remote))
       (should (equal (elpaish-check-recipe-dependencies 'disabled-bad-dep)
                      '(unregistered-fake-dependency-xyz)))
       (should (equal (elpaish-check-recipe-dependencies 'disabled-local)
                      '(unregistered-fake-dependency-xyz)))))))

(ert-deftest elpaish-test-disabled-streams ()
  "Test suppressing/disabling package builds on specific release streams."
  (elpaish-test-with-temp-env
   (let ((pkg-dir (expand-file-name "suppressed-pkg" temp-dir)))
     (elpaish-test-create-dummy-pkg pkg-dir "suppressed-pkg" "1.0.0" "Suppressed Stream Test")
     (elpaish-register-package 'suppressed-pkg pkg-dir :disabled-streams '(stable))
     (let ((recipe (gethash "suppressed-pkg" elpaish-registry)))
       (should (elpaish-recipe-disabled-for-stream-p recipe 'stable))
       (should-not (elpaish-recipe-disabled-for-stream-p recipe 'snapshot))
       (should-not (elpaish-recipe-disabled-for-stream-p recipe 'staging))
       ;; Build snapshot should succeed
       (should (elpaish-build-package recipe 'snapshot))
       ;; Build stable should be skipped
       (should-not (elpaish-build-package recipe 'stable))))))

(ert-deftest elpaish-test-disabled-recipe-skips-archive-but-allows-local-build ()
  "Test `:disabled t' omits archive publication while keeping local builds."
  (elpaish-test-with-temp-env
   (let ((active-dir (expand-file-name "active-pkg" temp-dir))
         (disabled-dir (expand-file-name "disabled-local-pkg" temp-dir)))
     (elpaish-test-create-dummy-pkg active-dir "active-pkg" "1.0.0" "Active Package")
     (elpaish-test-create-dummy-pkg disabled-dir "disabled-local-pkg" "1.0.0" "Disabled Local")
     (elpaish-register-package 'active-pkg active-dir)
     (elpaish-register-package 'disabled-local-pkg disabled-dir :disabled t)
     (elpaish-register-package 'disabled-remote-pkg "https://invalid.example.invalid/missing.git"
                               :disabled t)
     ;; Archive build omits both disabled packages (never cloning disabled-remote-pkg).
     (elpaish-build-all 'snapshot)
     (let* ((snap-dir (elpaish-stream-dir 'snapshot))
            (ac (elpaish-read-archive-contents snap-dir))
            (html (with-temp-buffer
                    (insert-file-contents (expand-file-name "index.html" snap-dir))
                    (buffer-string))))
       (should (gethash "active-pkg" ac))
       (should-not (gethash "disabled-local-pkg" ac))
       (should-not (gethash "disabled-remote-pkg" ac))
       (should (string-match-p "active-pkg" html))
       (should-not (string-match-p "disabled-local-pkg" html)))
     ;; Direct single-package build (used by local install) still succeeds.
     (let* ((rec (gethash "disabled-local-pkg" elpaish-registry))
            (artifact (elpaish-build-package rec 'snapshot)))
       (should artifact)
       (should (file-exists-p artifact))))))

(ert-deftest elpaish-test-resolve-repo-path-reclones-when-origin-changes ()
  "Test `elpaish--resolve-repo-path' replaces a cached clone whose origin URL changed."
  (elpaish-test-with-temp-env
   (let ((repo-a (expand-file-name "upstream-a" temp-dir))
         (repo-b (expand-file-name "fork-b" temp-dir)))
     (dolist (pair (list (cons repo-a "Upstream A")
                         (cons repo-b "Fork B")))
       (let ((dir (car pair)))
         (elpaish-test-create-dummy-pkg dir "retargeted" "1.0.0" (cdr pair))
         (elpaish--git-run dir "init" "-q" "-b" "main")
         (elpaish--git-run dir "add" ".")
         (elpaish--git-run dir "-c" "user.name=t" "-c" "user.email=t@example.org"
                           "-c" "commit.gpgsign=false" "commit" "-q" "-m" "init")))
     (cl-letf (((symbol-function 'elpaish--remote-url-p) (lambda (_) t)))
       (elpaish-register-package 'retargeted repo-a :branch "main")
       (let ((dir (elpaish--resolve-repo-path (gethash "retargeted" elpaish-registry))))
         (should (equal (elpaish--git-string dir "remote" "get-url" "origin") repo-a))
         (should (equal (elpaish--current-hash dir) (elpaish--current-hash repo-a))))
       (clrhash elpaish--resolved-repo-path-cache)
       (elpaish-register-package 'retargeted repo-b :branch "main")
       (let ((dir (elpaish--resolve-repo-path (gethash "retargeted" elpaish-registry))))
         (should (equal (elpaish--git-string dir "remote" "get-url" "origin") repo-b))
         (should (equal (elpaish--current-hash dir) (elpaish--current-hash repo-b))))))))

(ert-deftest elpaish-test-resolve-repo-path-errors-on-git-clone-failure ()
  "Test `elpaish--resolve-repo-path' signals an error when git clone fails."
  (elpaish-test-with-temp-env
   (elpaish-register-package 'broken-remote "https://invalid.example.invalid/missing.git")
   (let ((rec (gethash "broken-remote" elpaish-registry)))
     (cl-letf (((symbol-function 'call-process)
                (lambda (_prog _in dest _disp &rest _args)
                  (when (and (consp dest) (car dest))
                    (insert "fatal: repository not found\n"))
                  128)))
       (let ((err (should-error (elpaish--resolve-repo-path rec) :type 'error)))
         (should (string-match-p "git clone" (error-message-string err)))
         (should (string-match-p "repository not found" (error-message-string err))))))))

(ert-deftest elpaish-test-build-all-reports-build-errors-distinct-from-preflight ()
  "Test `elpaish-build-all' distinguishes build errors from preflight quarantines."
  (elpaish-test-with-temp-env
   (let ((pkg-dir (expand-file-name "err-pkg" temp-dir))
         (elpaish-run-preflight nil))
     (elpaish-test-create-dummy-pkg pkg-dir "err-pkg" "1.0.0" "Error Pkg")
     (elpaish-register-package 'err-pkg pkg-dir)
     (cl-letf (((symbol-function 'elpaish-build-package)
                (lambda (&rest _) (error "boom"))))
       (let ((err (should-error (elpaish-build-all 'snapshot) :type 'error)))
         (should (string-match-p "ELPAish build failed for 1 package(s)"
                                 (error-message-string err)))
         (should (string-match-p "boom" (error-message-string err)))
         (should-not (string-match-p "during preflight"
                                     (error-message-string err))))))))
(ert-deftest elpaish-test-bundle-readme-and-license ()
  "Test that README and LICENSE files are bundled into packages."
  (elpaish-test-with-temp-env
   (let ((pkg-dir (expand-file-name "bundled-pkg" temp-dir)))
     (elpaish-test-create-dummy-pkg pkg-dir "bundled-pkg" "1.0.0" "Bundled Doc Test")
     ;; Write README.md and LICENSE
     (with-temp-file (expand-file-name "README.md" pkg-dir)
       (insert "# Bundled Package\nDocumentation here.\n"))
     (with-temp-file (expand-file-name "LICENSE" pkg-dir)
       (insert "GPL-3.0-or-later\n"))
     (elpaish-register-package 'bundled-pkg pkg-dir :doc "https://example.com/doc")
     (let* ((recipe (gethash "bundled-pkg" elpaish-registry))
            (files (elpaish--collect-files pkg-dir (elpaish-recipe-files recipe) "bundled-pkg" recipe)))
       (should (member "README.md" files))
       (should (member "LICENSE" files))
       (let ((artifact (elpaish-build-package recipe 'snapshot)))
         (should (string-suffix-p ".tar" artifact)))))))

(ert-deftest elpaish-test-bundle-org-files-default ()
  "Test that org documentation files in root and docs/ are bundled by default."
  (elpaish-test-with-temp-env
   (let ((pkg-dir (expand-file-name "org-doc-pkg" temp-dir)))
     (elpaish-test-create-dummy-pkg pkg-dir "org-doc-pkg" "1.0.0" "Org Doc Bundle Test")
     (make-directory (expand-file-name "docs" pkg-dir) t)
     (make-directory (expand-file-name "tests" pkg-dir) t)
     (make-directory (expand-file-name ".hidden" pkg-dir) t)
     ;; Write org doc files
     (with-temp-file (expand-file-name "README.org" pkg-dir)
       (insert "* Org Doc Package\nDocumentation in root.\n"))
     (with-temp-file (expand-file-name "docs/guide.org" pkg-dir)
       (insert "* User Guide\nDetailed guide.\n"))
     (with-temp-file (expand-file-name "docs/api.org" pkg-dir)
       (insert "* API Reference\nGenerated API.\n"))
     ;; Files that must NOT be bundled
     (with-temp-file (expand-file-name "tests/test.org" pkg-dir)
       (insert "* Test notes\n"))
     (with-temp-file (expand-file-name ".hidden/internal.org" pkg-dir)
       (insert "* Hidden\n"))
     (elpaish-register-package 'org-doc-pkg pkg-dir)
     (let* ((recipe (gethash "org-doc-pkg" elpaish-registry))
            (files (elpaish--collect-files pkg-dir (elpaish-recipe-files recipe) "org-doc-pkg" recipe)))
       (should (member "README.org" files))
       (should (member "docs/guide.org" files))
       (should (member "docs/api.org" files))
       (should-not (member "tests/test.org" files))
       (should-not (member ".hidden/internal.org" files))
       (let ((artifact (elpaish-build-package recipe 'snapshot)))
         (should (string-suffix-p ".tar" artifact)))))))

(ert-deftest elpaish-test-bundle-org-files-filtering-and-exclusion ()
  "Test filtering and exclusion options for org documentation bundling."
  (elpaish-test-with-temp-env
   (let ((pkg-dir (expand-file-name "org-filter-pkg" temp-dir)))
     (elpaish-test-create-dummy-pkg pkg-dir "org-filter-pkg" "1.0.0" "Org Filter Test")
     (make-directory (expand-file-name "docs" pkg-dir) t)
     (make-directory (expand-file-name "drafts" pkg-dir) t)
     (with-temp-file (expand-file-name "docs/public.org" pkg-dir)
       (insert "* Public\n"))
     (with-temp-file (expand-file-name "docs/internal.org" pkg-dir)
       (insert "* Internal\n"))
     (with-temp-file (expand-file-name "drafts/wip.org" pkg-dir)
       (insert "* Draft\n"))

     ;; 1. Test :org-files nil (opt-out)
     (elpaish-register-package 'org-no-docs pkg-dir :org-files nil)
     (let* ((rec (gethash "org-no-docs" elpaish-registry))
            (files (elpaish--collect-files pkg-dir (elpaish-recipe-files rec) "org-no-docs" rec)))
       (should-not (member "docs/public.org" files))
       (should-not (member "drafts/wip.org" files)))

     ;; 2. Test :org-files with prefix list
     (elpaish-register-package 'org-prefix-docs pkg-dir :org-files '("docs"))
     (let* ((rec (gethash "org-prefix-docs" elpaish-registry))
            (files (elpaish--collect-files pkg-dir (elpaish-recipe-files rec) "org-prefix-docs" rec)))
       (should (member "docs/public.org" files))
       (should-not (member "drafts/wip.org" files)))

     ;; 3. Test :exclude-files on org documentation
     (elpaish-register-package 'org-ex-docs pkg-dir :exclude-files '("docs/internal.org" "drafts/*"))
     (let* ((rec (gethash "org-ex-docs" elpaish-registry))
            (files (elpaish--collect-files pkg-dir (elpaish-recipe-files rec) "org-ex-docs" rec)))
       (should (member "docs/public.org" files))
       (should-not (member "docs/internal.org" files))
       (should-not (member "drafts/wip.org" files))))))

(ert-deftest elpaish-test-multi-glob-packages-files ()
  "Test loading package definitions from a list of globs."
  (elpaish-test-with-temp-env
   (let* ((recipes-dir (expand-file-name "recipes" temp-dir))
          (file1 (expand-file-name "pkg1.el" recipes-dir))
          (file2 (expand-file-name "pkg2.el" recipes-dir)))
     (make-directory recipes-dir t)
     (with-temp-file file1
       (insert "(elpaish-register-package 'glob-pkg-1 \"/tmp/p1\" :summary \"Glob 1\")\n"))
     (with-temp-file file2
       (insert "(elpaish-register-package 'glob-pkg-2 \"/tmp/p2\" :summary \"Glob 2\")\n"))
     (let ((elpaish-packages-files (list (expand-file-name "*.el" recipes-dir))))
       (elpaish-load-packages)
       (should (gethash "glob-pkg-1" elpaish-registry))
       (should (gethash "glob-pkg-2" elpaish-registry))))))

(ert-deftest elpaish-test-build-single-package ()
  "Test `elpaish-build-single' command."
  (elpaish-test-with-temp-env
   (let ((pkg-dir (expand-file-name "single-build-pkg" temp-dir)))
     (elpaish-test-create-dummy-pkg pkg-dir "single-build-pkg" "1.0.0" "Single Build Test")
     (elpaish-register-package 'single-build-pkg pkg-dir)
     (elpaish-build-single "single-build-pkg" 'snapshot)
     (should (file-exists-p (expand-file-name "snapshot/archive-contents" elpaish-output-dir)))
     (should (file-exists-p (expand-file-name "snapshot/index.html" elpaish-output-dir)))
     (should (file-exists-p (expand-file-name "index.html" elpaish-output-dir))))))

(ert-deftest elpaish-test-transient-menu-defined ()
  "Test that transient menu `elpaish-menu' exists."
  (should (fboundp 'elpaish-menu)))

(ert-deftest elpaish-test-register-package-descriptive-parameter-names ()
  "Test registering a package with full descriptive path parameters."
  (elpaish-test-with-temp-env
   (let ((recipe (elpaish-register-package
                  'descriptive-pkg
                  "/tmp/descriptive-repo"
                  :source-directory-path "lisp"
                  :test-directory-path "test"
                  :disabled-streams '(stable))))
     (should (equal (elpaish-recipe-repository-path recipe) "/tmp/descriptive-repo"))
     (should (equal (elpaish-recipe-source-directory-path recipe) "lisp"))
     (should (equal (elpaish-recipe-test-directory-path recipe) "test"))
     (should (elpaish-recipe-disabled-for-stream-p recipe 'stable)))))

(ert-deftest elpaish-test-modus-theme-toggle ()
  "Test switching between `modus-operandi' and `modus-vivendi' themes."
  (let ((elpaish-modus-theme 'modus-operandi))
    (should (equal (elpaish-css-color 'bg-main) "#ffffff"))
    (should (equal (elpaish-css-color 'fg-main) "#000000")))
  (let ((elpaish-modus-theme 'modus-vivendi))
    (should (equal (elpaish-css-color 'bg-main) "#000000"))
    (should (equal (elpaish-css-color 'fg-main) "#ffffff"))))

(ert-deftest elpaish-test-website-format-reqs ()
  "Test formatting dependency requirements without lisp S-expressions."
  (should (equal (elpaish-website--format-reqs nil) "None"))
  (should (equal (elpaish-website--format-reqs '((emacs (27 1)) (magit (3 0 0))))
                 "emacs (>= 27.1), magit (>= 3.0.0)"))
  (should (equal (elpaish-website--format-reqs '((emacs "28.1") (seq "2.0")))
                 "emacs (>= 28.1), seq (>= 2.0)"))
  (should (equal (elpaish-website--format-reqs '(compat (json (0))))
                 "compat, json")))

(ert-deftest elpaish-test-website-file-sha256 ()
  "Test SHA256 checksum computation for package files."
  (elpaish-test-with-temp-env
   (let ((test-file (expand-file-name "test.txt" temp-dir)))
     (with-temp-file test-file
       (insert "hello elpaish"))
     (should (equal (elpaish-website--file-sha256 test-file)
                    (secure-hash 'sha256 "hello elpaish")))
     (should-not (elpaish-website--file-sha256 "/nonexistent/path")))))

(ert-deftest elpaish-test-top-navbar-positioning ()
  "Test that the navigation bar appears below the page title."
  (elpaish-test-with-temp-env
   (let ((pkg-dir (expand-file-name "nav-pkg" temp-dir)))
     (elpaish-test-create-dummy-pkg pkg-dir "nav-pkg" "1.0.0" "Nav Test")
     (elpaish-register-package 'nav-pkg pkg-dir)
     (elpaish-build-package (gethash "nav-pkg" elpaish-registry) 'snapshot)
     (elpaish-generate-stream-index 'snapshot)
     (elpaish-generate-top-index)
     ;; In top index: h1 appears before navbar
     (with-temp-buffer
       (insert-file-contents (expand-file-name "index.html" elpaish-output-dir))
       (let ((h1-pos (search-forward "<h1>" nil t))
             (nav-pos (search-forward "<nav class=\"navbar\">" nil t)))
         (should (and h1-pos nav-pos (< h1-pos nav-pos)))))
     ;; In stream index: h1 appears before navbar
     (with-temp-buffer
       (insert-file-contents (expand-file-name "snapshot/index.html" elpaish-output-dir))
       (let ((h1-pos (search-forward "<h1>" nil t))
             (nav-pos (search-forward "<nav class=\"navbar\">" nil t)))
         (should (and h1-pos nav-pos (< h1-pos nav-pos))))))))

(ert-deftest elpaish-test-server-persistence-across-builds ()
  "Test that running preview server persists across `elpaish-build-all'."
  (elpaish-test-with-temp-env
   (let ((pkg-dir (expand-file-name "persist-pkg" temp-dir))
         (test-port (+ 18000 (random 2000))))
     (elpaish-test-create-dummy-pkg pkg-dir "persist-pkg" "1.0.0" "Server Persist Test")
     (elpaish-register-package 'persist-pkg pkg-dir)
     (elpaish-build-all 'snapshot)
     (elpaish-serve-local test-port elpaish-output-dir)
     (should (elpaish-server-running-p))
     ;; Run build-all while server is running
     (elpaish-build-all 'snapshot)
     (should (elpaish-server-running-p))
     ;; Run build-single while server is running
     (elpaish-build-single 'persist-pkg 'snapshot)
     (should (elpaish-server-running-p)))))
(ert-deftest elpaish-test-two-row-detail-layout ()
  "Test that package catalogs emit distinct rows for the main entry and detail view."
  (elpaish-test-with-temp-env
   (let ((pkg-dir (expand-file-name "row-pkg" temp-dir)))
     (elpaish-test-create-dummy-pkg pkg-dir "row-pkg" "1.0.0" "Row Layout Test")
     (elpaish-register-package 'row-pkg pkg-dir)
     (elpaish-build-package (gethash "row-pkg" elpaish-registry) 'snapshot)
     (elpaish-generate-stream-index 'snapshot)
     (with-temp-buffer
       (insert-file-contents (expand-file-name "snapshot/index.html" elpaish-output-dir))
       (goto-char (point-min))
       (should (search-forward "class=\"pkg-row\"" nil t))
       (goto-char (point-min))
       (should (search-forward "class=\"pkg-detail-row\"" nil t))
       (goto-char (point-min))
       (should (search-forward "colspan=\"5\"" nil t))))))

(ert-deftest elpaish-test-build-recompile-command ()
  "Test that `recompile' or `g' in `*elpaish-build*' re-runs `elpaish-build-all'."
  (elpaish-test-with-temp-env
   (let ((pkg-dir (expand-file-name "recompile-pkg" temp-dir)))
     (elpaish-test-create-dummy-pkg pkg-dir "recompile-pkg" "1.0.0" "Recompile Test")
     (elpaish-register-package 'recompile-pkg pkg-dir)
     (elpaish-build-all 'snapshot)
     (let ((buf (get-buffer elpaish-build-buffer-name)))
       (should buf)
       (with-current-buffer buf
         (should (eq major-mode 'elpaish-build-mode))
         (should (eq revert-buffer-function #'elpaish-build-recompile))
         (should (eq (key-binding (kbd "g")) #'elpaish-build-recompile))
         ;; Call recompile
         (elpaish-build-recompile)
         (should (file-exists-p (expand-file-name "snapshot/archive-contents" elpaish-output-dir))))))))

(ert-deftest elpaish-test-sha256-file-generation-and-icon-link ()
  "Test that SHA256 checksum files are written and linked in catalog pages."
  (elpaish-test-with-temp-env
   (let ((pkg-dir (expand-file-name "sha-pkg" temp-dir)))
     (elpaish-test-create-dummy-pkg pkg-dir "sha-pkg" "1.0.0" "SHA256 Test")
     (elpaish-register-package 'sha-pkg pkg-dir)
     (let ((dest (elpaish-build-package (gethash "sha-pkg" elpaish-registry) 'snapshot)))
       (should dest)
       (let ((sha-file (concat dest ".sha256"))
             (index-file (expand-file-name "snapshot/index.html" elpaish-output-dir)))
         (elpaish-generate-stream-index 'snapshot)
         (should (file-exists-p sha-file))
         (with-temp-buffer
           (insert-file-contents sha-file)
           (should (search-forward "sha-pkg" nil t)))
         ;; Verify icon link in HTML
         (with-temp-buffer
           (insert-file-contents index-file)
           (goto-char (point-min))
           (should (search-forward "icon-checksum" nil t))
           (goto-char (point-min))
           (should (search-forward "SHA256 checksum file" nil t))))))))

(ert-deftest elpaish-test-build-website-command ()
  "Test `elpaish-build-website' command regenerates all HTML pages without rebuilding archives."
  (elpaish-test-with-temp-env
   (let ((pkg-dir (expand-file-name "site-only-pkg" temp-dir)))
     (elpaish-test-create-dummy-pkg pkg-dir "site-only-pkg" "1.0.0" "Site Only Test")
     (elpaish-register-package 'site-only-pkg pkg-dir)
     (setf (elpaish-recipe-version-for-stream (gethash "site-only-pkg" elpaish-registry) 'snapshot) "1.0.0")
     ;; Build website only
     (elpaish-build-website elpaish-output-dir)
     (should (file-exists-p (expand-file-name "index.html" elpaish-output-dir)))
     (should (file-exists-p (expand-file-name "about.html" elpaish-output-dir)))
     (should (file-exists-p (expand-file-name "snapshot/index.html" elpaish-output-dir)))
     (should (file-exists-p (expand-file-name "stable/index.html" elpaish-output-dir)))
     (should (file-exists-p (expand-file-name "staging/index.html" elpaish-output-dir))))))
(ert-deftest elpaish-test-run-checks-compile-buffer-success ()
  "Test `elpaish-run-checks' pipes output to a compilation buffer on passing package."
  (elpaish-test-with-temp-env
   (let ((pkg-dir (expand-file-name "good-pkg" temp-dir)))
     (elpaish-test-create-dummy-pkg pkg-dir "good-pkg" "1.0.0" "Good Test Package")
     (let ((res (elpaish-run-checks pkg-dir))
           (buf (get-buffer (elpaish-check--get-buffer-name pkg-dir))))
       (should res)
       (should buf)
       (with-current-buffer buf
         (should (derived-mode-p 'compilation-mode))
         (should (eq major-mode 'elpaish-check-mode))
         (goto-char (point-min))
         (should (search-forward "=== ELPAish Checks: good-pkg ===" nil t))
         (should (search-forward "1. Running check-parens" nil t))
         (should (search-forward "✓ check-parens passed" nil t))
         (should (search-forward "✓ byte-compilation passed" nil t))
         (should (search-forward "=== Checks PASSED" nil t))
         (should (search-forward "Compilation finished" nil t)))))))

(ert-deftest elpaish-test-run-checks-compile-buffer-failure ()
  "Test `elpaish-run-checks' pipes error output and parses compilation errors on broken package."
  (elpaish-test-with-temp-env
   (let ((pkg-dir (expand-file-name "broken-pkg" temp-dir)))
     (make-directory pkg-dir t)
     (with-temp-file (expand-file-name "broken-pkg.el" pkg-dir)
       (insert ";;; broken-pkg.el --- Broken -*- lexical-binding: t; -*-\n")
       (insert "(defun broken (x (missing-close-paren)\n")
       (insert "(provide 'broken-pkg)\n"))
     (let ((res (elpaish-run-checks pkg-dir))
           (buf (get-buffer (elpaish-check--get-buffer-name pkg-dir))))
       (should-not res)
       (should buf)
       (with-current-buffer buf
         (should (derived-mode-p 'compilation-mode))
         (should (eq major-mode 'elpaish-check-mode))
         (goto-char (point-min))
         (should (search-forward "=== ELPAish Checks: broken-pkg ===" nil t))
         (should (search-forward "error: check-parens:" nil t))
         (should (search-forward "=== Checks FAILED" nil t))
         (should (search-forward "Compilation exited abnormally" nil t))
         (should (> compilation-num-errors-found 0)))))))

(ert-deftest elpaish-test-view-check-log ()
  "Test `elpaish-view-check-log' displays the check compilation buffer."
  (elpaish-test-with-temp-env
   (let ((elpaish-check-buffer-name "*elpaish-test-check-view*"))
     (elpaish-view-check-log)
     (let ((buf (get-buffer (elpaish-check--get-buffer-name))))
       (should buf)
       (with-current-buffer buf
         (should (derived-mode-p 'compilation-mode))
         (should (eq major-mode 'elpaish-check-mode)))))))
(ert-deftest elpaish-test-project-has-el-files-p ()
  "Test `elpaish-check-project-has-el-files-p' detection of .el files."
  (elpaish-test-with-temp-env
   (let ((pkg-dir (expand-file-name "has-el" temp-dir))
         (empty-dir (expand-file-name "no-el" temp-dir)))
     (make-directory pkg-dir t)
     (make-directory empty-dir t)
     (with-temp-file (expand-file-name "foo.el" pkg-dir)
       (insert ";;; foo.el\n"))
     (should (elpaish-check-project-has-el-files-p pkg-dir))
     (should-not (elpaish-check-project-has-el-files-p empty-dir)))))

(ert-deftest elpaish-test-setup-compile-command ()
  "Test `elpaish-check-setup-compile-command' sets `compile-command' buffer-locally."
  (elpaish-test-with-temp-env
   (let ((pkg-dir (expand-file-name "builder-pkg" temp-dir)))
     (make-directory pkg-dir t)
     (with-temp-file (expand-file-name "builder-pkg.el" pkg-dir)
       (insert ";;; builder-pkg.el\n"))
     (with-temp-buffer
       (setq-local default-directory (file-name-as-directory pkg-dir))
       (emacs-lisp-mode)
       (elpaish-check-setup-compile-command pkg-dir)
       (should (string-prefix-p "emacsclient --eval" compile-command))
       (should (string-match-p "elpaish-run-checks" compile-command))
       (should (string-match-p "builder-pkg" compile-command))))))

(ert-deftest elpaish-test-maybe-setup-builder ()
  "Test `elpaish-check-maybe-setup-builder' hook sets `compile-command' on .el buffers."
  (elpaish-test-with-temp-env
   (let ((pkg-dir (expand-file-name "hook-pkg" temp-dir)))
     (make-directory pkg-dir t)
     (let ((el-file (expand-file-name "hook-pkg.el" pkg-dir)))
       (with-temp-file el-file
         (insert ";;; hook-pkg.el\n"))
       (with-temp-buffer
         (setq-local buffer-file-name el-file)
         (setq-local default-directory (file-name-as-directory pkg-dir))
         (emacs-lisp-mode)
         (elpaish-check-maybe-setup-builder)
         (should (string-match-p "elpaish-run-checks" compile-command)))))))

(ert-deftest elpaish-test-check-buffer-name-formatting ()
  "Test that check compilation buffer name formats as *<project-name>-checks*."
  (elpaish-test-with-temp-env
   (let* ((elpaish-check-buffer-name nil)
          (name (elpaish-check-buffer-name "/path/to/my-package/")))
     (should (equal name "*my-package-checks*")))))

(ert-deftest elpaish-test-http-resolve-path-traversal-protection ()
  "Test `elpaish--http-resolve-path' prevents directory traversal outside doc-root."
  (elpaish-test-with-temp-env
   (let ((doc-root (expand-file-name "public/" temp-dir)))
     (make-directory doc-root t)
     (with-temp-file (expand-file-name "index.html" doc-root)
       (insert "<h1>Index</h1>"))
     (make-directory (expand-file-name "snapshot" doc-root) t)
     (with-temp-file (expand-file-name "snapshot/index.html" doc-root)
       (insert "<h1>Snapshot</h1>"))

     ;; Valid paths
     (should (equal (elpaish--http-resolve-path "/" doc-root)
                    (expand-file-name "index.html" doc-root)))
     (should (equal (elpaish--http-resolve-path "/snapshot/" doc-root)
                    (expand-file-name "snapshot/index.html" doc-root)))
     (should (equal (elpaish--http-resolve-path "index.html" doc-root)
                    (expand-file-name "index.html" doc-root)))

     ;; Path traversal attempts should be rejected (return nil)
     (should-not (elpaish--http-resolve-path "../secret.txt" doc-root))
     (should-not (elpaish--http-resolve-path "../../etc/passwd" doc-root))
     (should-not (elpaish--http-resolve-path "/../secret.txt" doc-root)))))

(ert-deftest elpaish-test-keyring-setup-streams ()
  "Test `elpaish-keyring-setup' configures `package-archives' entries."
  (elpaish-test-with-temp-env
   (let ((package-archives nil))
     (elpaish-keyring-setup 'snapshot)
     (should (assoc "snapshot" package-archives))
     (should (string-match-p "/snapshot/" (cdr (assoc "snapshot" package-archives)))))
   (let ((package-archives nil))
     (elpaish-keyring-setup 'stable)
     (should (assoc "stable" package-archives))
     (should (string-match-p "/stable/" (cdr (assoc "stable" package-archives)))))
   (let ((package-archives nil))
     (elpaish-keyring-setup 'staging)
     (should (assoc "staging" package-archives))
     (should (string-match-p "/staging/" (cdr (assoc "staging" package-archives)))))))

(ert-deftest elpaish-test-package-header-p-validation ()
  "Test `elpaish--package-header-p' detects valid and invalid package files."
  (elpaish-test-with-temp-env
   (let ((valid-file (expand-file-name "valid.el" temp-dir))
         (invalid-file (expand-file-name "invalid.el" temp-dir))
         (non-existent (expand-file-name "missing.el" temp-dir)))
     (with-temp-file valid-file
       (insert ";;; valid.el --- Valid package summary -*- lexical-binding: t; -*-\n"))
     (with-temp-file invalid-file
       (insert ";; Not a valid package header\n(defun foo ())\n"))
     (should (elpaish--package-header-p valid-file))
     (should-not (elpaish--package-header-p invalid-file))
     (should-not (elpaish--package-header-p non-existent)))))

(ert-deftest elpaish-test-signing-key-expiration-helper ()
  "Test `elpaish-verify-signing-key--subkey-expired-p' subkey expiration check."
  (let* ((now (float-time))
         (future-key (epg-make-sub-key nil nil nil nil nil nil nil (+ now 10000)))
         (never-key (epg-make-sub-key nil nil nil nil nil nil nil 0))
         (past-key (epg-make-sub-key nil nil nil nil nil nil nil (- now 10000))))
    (should-not (elpaish-verify-signing-key--subkey-expired-p future-key))
    (should-not (elpaish-verify-signing-key--subkey-expired-p never-key))
    (should (elpaish-verify-signing-key--subkey-expired-p past-key))))

(ert-deftest elpaish-test-ensure-package-dependencies ()
  "Test `elpaish-ensure-package-dependencies' implicitly installs missing header dependencies."
  (elpaish-test-with-temp-env
   (let ((installed-log nil)
         (recipe (elpaish-recipe-create :name "demo-pkg"
                                       :repository-path "demo-pkg"
                                       :requires '((emacs "28.1") (dep-a "1.0") (dep-b "2.0")))))
     (cl-letf (((symbol-function 'package-installed-p) (lambda (p) (eq p 'dep-b)))
               ((symbol-function 'package-install) (lambda (p) (push p installed-log)))
               ((symbol-function 'package-refresh-contents) #'ignore)
               ((symbol-function 'package-initialize) #'ignore))
       (elpaish-ensure-package-dependencies recipe)
       (should (equal installed-log '(dep-a)))))))

(ert-deftest elpaish-test-bootstrap-packages-and-recipe-primitives ()
  "Test `elpaish-bootstrap-packages', `elpaish-extract-header-requires', and `elpaish-resolve-recipe'."
  (should (memq 'elpaish elpaish-bootstrap-packages))
  (should (memq 'compat elpaish-bootstrap-packages))
  (elpaish-test-with-temp-env
   (let ((pkg-file (expand-file-name "prim.el" temp-dir)))
     (with-temp-file pkg-file
       (insert ";;; prim.el --- Primitive test -*- lexical-binding: t; -*-\n"
               ";; Version: 0.1.0\n"
               ";; Package-Requires: ((emacs \"29.1\") (compat \"30.0.0.0\"))\n"
               "(provide 'prim)\n"))
     (let ((reqs (elpaish-extract-header-requires pkg-file)))
       (should (assq 'emacs reqs))
       (should (assq 'compat reqs)))
     (let ((rec (elpaish-register-package 'prim temp-dir)))
       (should (eq (elpaish-resolve-recipe 'prim) rec))
       (should (eq (elpaish-resolve-recipe "prim") rec))
       (should-not (elpaish-resolve-recipe 'missing-pkg))))))

(ert-deftest elpaish-test-build-source-artifact ()
  "Test `elpaish-build-source-artifact' builds a clean tarball/el artifact from a directory."
  (elpaish-test-with-temp-env
   (let ((repo (expand-file-name "srcpkg" temp-dir))
         (out (expand-file-name "out" temp-dir)))
     (elpaish-test-create-dummy-pkg repo "srcpkg" "1.0" "Source artifact test")
     (let ((default-directory repo))
       (call-process "git" nil nil nil "init" "-b" "main")
       (call-process "git" nil nil nil "config" "user.email" "test@example.com")
       (call-process "git" nil nil nil "config" "user.name" "Test")
       (call-process "git" nil nil nil "add" ".")
       (call-process "git" nil nil nil "commit" "-m" "init"))
     (let ((res (elpaish-build-source-artifact repo :output-dir out :stream 'snapshot)))
       (should (file-exists-p (plist-get res :artifact)))
       (should (elpaish-recipe-p (plist-get res :recipe)))
       (should (stringp (plist-get res :clean-hash)))
       (should (equal (plist-get res :name) "srcpkg"))))))

(ert-deftest elpaish-test-ensure-package-dependencies-user-error ()
  "Test `elpaish-ensure-package-dependencies' signals user-error when package-archives is nil."
  (elpaish-test-with-temp-env
   (let ((package-archives nil)
         (recipe (elpaish-recipe-create :name "demo-pkg"
                                       :repository-path "demo-pkg"
                                       :requires '((emacs "28.1") (missing-dep "1.0")))))
     (cl-letf (((symbol-function 'package-installed-p) (lambda (_) nil)))
       (should-error (elpaish-ensure-package-dependencies recipe)
                     :type 'user-error)))))

(ert-deftest elpaish-test-ensure-package-dependencies-skips-registry-packages ()
  "Test `elpaish-ensure-package-dependencies' skips packages in `elpaish-registry'."
  (elpaish-test-with-temp-env
   (let ((installed-log nil)
         (elpaish-registry (make-hash-table :test 'equal))
         (recipe (elpaish-recipe-create :name "demo-pkg"
                                       :repository-path "demo-pkg"
                                       :requires '((emacs "28.1") (local-pkg "1.0") (remote-dep "2.0")))))
     (puthash "local-pkg" (elpaish-recipe-create :name "local-pkg" :repository-path "local-pkg") elpaish-registry)
     (cl-letf (((symbol-function 'package-installed-p) (lambda (_) nil))
               ((symbol-function 'package-install) (lambda (p) (push p installed-log)))
               ((symbol-function 'package-refresh-contents) #'ignore)
               ((symbol-function 'package-initialize) #'ignore))
       (elpaish-ensure-package-dependencies recipe)
       (should (equal installed-log '(remote-dep)))))))

(ert-deftest elpaish-test-ensure-package-dependencies-continues-on-install-error ()
  "Test `elpaish-ensure-package-dependencies' continues when package-install errors."
  (elpaish-test-with-temp-env
   (let ((attempted nil)
         (recipe (elpaish-recipe-create :name "demo-pkg"
                                       :repository-path "demo-pkg"
                                       :requires '((emacs "28.1") (broken-dep "1.0") (good-dep "2.0")))))
     (cl-letf (((symbol-function 'package-installed-p) (lambda (_) nil))
               ((symbol-function 'package-install)
                (lambda (p)
                  (push p attempted)
                  (when (eq p 'broken-dep)
                    (error "Package `broken-dep' is unavailable"))))
               ((symbol-function 'package-refresh-contents) #'ignore)
               ((symbol-function 'package-initialize) #'ignore))
       (elpaish-ensure-package-dependencies recipe)
       (should (equal (reverse attempted) '(good-dep broken-dep)))))))

(ert-deftest elpaish-test-ensure-package-dependencies-bare-symbol-requires ()
  "Test `elpaish-ensure-package-dependencies' handles bare symbol requirements."
  (elpaish-test-with-temp-env
   (let ((installed-log nil)
         (recipe (elpaish-recipe-create :name "demo-pkg"
                                       :repository-path "demo-pkg"
                                       :requires '(bare-dep (dep-spec "1.0")))))
     (cl-letf (((symbol-function 'package-installed-p) (lambda (_) nil))
               ((symbol-function 'package-install) (lambda (p) (push p installed-log)))
               ((symbol-function 'package-refresh-contents) #'ignore)
               ((symbol-function 'package-initialize) #'ignore))
       (elpaish-ensure-package-dependencies recipe)
       (should (equal installed-log '(bare-dep dep-spec)))))))

(ert-deftest elpaish-test-ensure-package-dependencies-direct-file-path ()
  "Test `elpaish-ensure-package-dependencies' accepts a direct file path."
  (elpaish-test-with-temp-env
   (let* ((installed-log nil)
          (pkg-file (expand-file-name "demo.el" temp-dir)))
     (with-temp-file pkg-file
       (insert ";;; demo.el --- Demo -*- lexical-binding: t; -*-\n"
               ";; Version: 0.1\n"
               ";; Package-Requires: ((file-dep \"1.0\"))\n"
               "(provide 'demo)\n"))
     (cl-letf (((symbol-function 'package-installed-p) (lambda (_) nil))
               ((symbol-function 'package-install) (lambda (p) (push p installed-log)))
               ((symbol-function 'package-refresh-contents) #'ignore)
               ((symbol-function 'package-initialize) #'ignore))
       (elpaish-ensure-package-dependencies pkg-file)
       (should (equal installed-log '(file-dep)))))))

(ert-deftest elpaish-test-ensure-package-dependencies-skips-disabled-without-local-checkout ()
  "Test `elpaish-ensure-package-dependencies' skips uncloned disabled recipes."
  (elpaish-test-with-temp-env
   (let ((installed-log nil)
         (local-dir (expand-file-name "disabled-local-deps" temp-dir)))
     (elpaish-test-create-dummy-pkg
      local-dir "disabled-local-deps" "1.0.0" "Disabled Local"
      '((local-dep "1.0")))
     (elpaish-register-package 'disabled-remote "https://invalid.example.invalid/missing.git"
                               :disabled t)
     (elpaish-register-package 'disabled-local-deps local-dir :disabled t)
     (let ((remote-rec (gethash "disabled-remote" elpaish-registry))
           (local-rec (gethash "disabled-local-deps" elpaish-registry)))
       (cl-letf (((symbol-function 'elpaish--resolve-repo-path)
                  (lambda (rec)
                    (if (equal (elpaish-recipe-name rec) "disabled-local-deps")
                        local-dir
                      (error "Unexpected remote clone for %s" (elpaish-recipe-name rec)))))
                 ((symbol-function 'package-installed-p) (lambda (_) nil))
                 ((symbol-function 'package-install) (lambda (p) (push p installed-log)))
                 ((symbol-function 'package-refresh-contents) #'ignore)
                 ((symbol-function 'package-initialize) #'ignore))
         (elpaish-ensure-package-dependencies remote-rec)
         (should (null installed-log))
         (elpaish-ensure-package-dependencies local-rec)
         (should (equal installed-log '(local-dep))))))))

(ert-deftest elpaish-test-recipe-exclude-files ()
  "Test `:exclude-files' filters matching files in `elpaish--collect-files'."
  (elpaish-test-with-temp-env
   (let ((pkg-dir (expand-file-name "ex-pkg" temp-dir)))
     (make-directory pkg-dir t)
     (with-temp-file (expand-file-name "ex-pkg.el" pkg-dir)
       (insert ";;; ex-pkg.el --- Test -*- lexical-binding: t; -*-\n(provide 'ex-pkg)\n"))
     (with-temp-file (expand-file-name "other-pkg.el" pkg-dir)
       (insert ";;; other-pkg.el --- Other -*- lexical-binding: t; -*-\n(provide 'other-pkg)\n"))
     (with-temp-file (expand-file-name "sibling-pkg-pkg.el" pkg-dir)
       (insert "(define-package \"sibling-pkg\" \"1.0.0\" \"Sibling\")\n"))
     (let* ((recipe (elpaish-register-package
                     'ex-pkg pkg-dir
                     :files '("*.el")
                     :exclude-files '("other-pkg.el")))
            (collected (elpaish--collect-files pkg-dir '("*.el") "ex-pkg" recipe)))
       (should (member "ex-pkg.el" collected))
       (should-not (member "other-pkg.el" collected))
       (should-not (member "sibling-pkg-pkg.el" collected))))))

(ert-deftest elpaish-test-collect-files-keeps-main-file-for-copied-recipe ()
  "A recipe copy (as deserialized in a sprite worker) keeps its own main file.
It must still exclude a genuinely different sibling recipe's entry point."
  (elpaish-test-with-temp-env
   (let ((pkg-dir (expand-file-name "twin-pkg" temp-dir)))
     (make-directory pkg-dir t)
     (with-temp-file (expand-file-name "twin.el" pkg-dir)
       (insert ";;; twin.el --- Test -*- lexical-binding: t; -*-\n(provide 'twin)\n"))
     (with-temp-file (expand-file-name "twin-extra.el" pkg-dir)
       (insert ";;; twin-extra.el --- Extra -*- lexical-binding: t; -*-\n(provide 'twin-extra)\n"))
     (let* ((recipe (elpaish-register-package 'twin pkg-dir :files '("*.el")))
            (copy (copy-sequence recipe)))
       (should-not (eq copy recipe))
       (should-not (elpaish--sibling-main-files copy))
       (should (member "twin.el" (elpaish--collect-files pkg-dir '("*.el") "twin" copy)))
       (elpaish-register-package 'twin-extra pkg-dir :files '("twin-extra.el"))
       (let ((collected (elpaish--collect-files pkg-dir '("*.el") "twin" copy)))
         (should (member "twin.el" collected))
         (should-not (member "twin-extra.el" collected)))))))

(ert-deftest elpaish-test-tar-package-from-pkg-descriptor ()
  "Test packaging from <name>-pkg.el and asset files without <name>.el."
  (elpaish-test-with-temp-env
   (let ((pkg-dir (expand-file-name "asset-pkg" temp-dir)))
     (make-directory pkg-dir t)
     (with-temp-file (expand-file-name "asset-pkg-pkg.el" pkg-dir)
       (insert "(define-package \"asset-pkg\" \"1.0.0\"\n  \"Asset Package Summary\"\n  '()\n  :url \"https://example.com/asset\"\n  :keywords '(\"assets\"))\n"))
     (with-temp-file (expand-file-name "key.asc" pkg-dir)
       (insert "-----BEGIN PGP PUBLIC KEY BLOCK-----\ntest\n-----END PGP PUBLIC KEY BLOCK-----\n"))
     (let ((recipe (elpaish-register-package
                    'asset-pkg pkg-dir
                    :files '("key.asc" "asset-pkg-pkg.el")
                    :preflight-skip t)))
       (let ((dest (elpaish-build-package recipe 'snapshot (expand-file-name "snapshot" elpaish-output-dir))))
         (should dest)
         (should (string-suffix-p ".tar" dest))
         (should (file-exists-p dest))
         (should (equal (elpaish-recipe-summary recipe) "Asset Package Summary"))
         (should (equal (elpaish-recipe-url recipe) "https://example.com/asset"))
         (should (equal (elpaish-recipe-keywords recipe) '("assets"))))))))


(ert-deftest elpaish-test-package-origin-labels-and-column ()
  "Test origin classification and rendering for fork, mirror, and tychoish."
  (elpaish-test-with-temp-env
   (let ((f-dir (expand-file-name "fork-pkg" temp-dir))
         (m-dir (expand-file-name "m-pkg" temp-dir))
         (tp-dir (expand-file-name "tp-pkg" temp-dir))
         (ty-dir (expand-file-name "tycho-pkg" temp-dir)))
     (elpaish-test-create-dummy-pkg f-dir "fork-pkg" "1.0.0" "Fork Test")
     (elpaish-test-create-dummy-pkg m-dir "m-pkg" "1.0.0" "Mirror Test")
     (elpaish-test-create-dummy-pkg tp-dir "tp-pkg" "1.0.0" "Third Party Test")
     (elpaish-test-create-dummy-pkg ty-dir "tycho-pkg" "1.0.0" "Tychoish Test")
     (elpaish-register-package 'fork-pkg f-dir :fork t)
     (elpaish-register-package 'm-pkg m-dir :mirror t)
     (elpaish-register-package 'tp-pkg tp-dir :external t)
     (elpaish-register-package 'tycho-pkg ty-dir)
     (let ((r-fork (gethash "fork-pkg" elpaish-registry))
           (r-m (gethash "m-pkg" elpaish-registry))
           (r-tp (gethash "tp-pkg" elpaish-registry))
           (r-ty (gethash "tycho-pkg" elpaish-registry)))
       (should (elpaish-recipe-fork-p r-fork))
       (should (equal (elpaish-recipe-origin-label r-fork) "fork"))
       (should (elpaish-recipe-external-p r-m))
       (should (equal (elpaish-recipe-origin-label r-m) "mirror"))
       (should (elpaish-recipe-external-p r-tp))
       (should (equal (elpaish-recipe-origin-label r-tp) "mirror"))
       (should-not (elpaish-recipe-fork-p r-ty))
       (should-not (elpaish-recipe-external-p r-ty))
       (should (equal (elpaish-recipe-origin-label r-ty) "tychoish"))
       (elpaish-build-all 'snapshot)
       (elpaish-generate-stream-index 'snapshot)
       (let ((index-file (expand-file-name "snapshot/index.html" elpaish-output-dir)))
         (with-temp-buffer
           (insert-file-contents index-file)
           (goto-char (point-min))
           (should (search-forward "<th class=\"pkg-origin-cell\">Source</th>" nil t))
           (goto-char (point-min))
           (should (search-forward "pkg-fork-tag" nil t))
           (goto-char (point-min))
           (should (search-forward ">fork</span>" nil t))
           (goto-char (point-min))
           (should (search-forward "pkg-mirror-tag" nil t))
           (goto-char (point-min))
           (should (search-forward ">mirror</span>" nil t))
           (goto-char (point-min))
           (should (search-forward "pkg-tychoish-tag" nil t))
           (goto-char (point-min))
           (should (search-forward ">tychoish</span>" nil t))))))))

(ert-deftest elpaish-test-tar-package-info-default-opt-in ()
  "Test that by default (without :info-files), documentation files are not converted."
  (elpaish-test-with-temp-env
   (let ((pkg-dir (expand-file-name "defaultdocpkg" temp-dir))
         (out-dir (expand-file-name "snapshot" elpaish-output-dir)))
     (make-directory (expand-file-name "docs" pkg-dir) t)
     (with-temp-file (expand-file-name "defaultdocpkg.el" pkg-dir)
       (insert ";;; defaultdocpkg.el --- Default Doc Pkg -*- lexical-binding: t; -*-\n")
       (insert ";;; Version: 1.0.0\n")
       (insert ";;; URL: https://example.com/defaultdoc\n")
       (insert ";;; Commentary:\n;; Default doc commentary.\n")
       (insert ";;; Code:\n(defun defaultdocpkg-fn () t)\n(provide 'defaultdocpkg)\n;;; defaultdocpkg.el ends here\n"))
     (with-temp-file (expand-file-name "docs/manual.org" pkg-dir)
       (insert "#+title: Default Doc Manual\n* Overview\nRaw documentation.\n"))
     (let* ((elpaish-registry (make-hash-table :test 'equal))
            (recipe (elpaish-register-package
                     'defaultdocpkg pkg-dir
                     :files '("defaultdocpkg.el" "docs/manual.org")
                     :preflight-skip t)))
       (cl-letf (((symbol-function 'elpaish-derive-version) (lambda (&rest _) "1.0.0")))
         (let ((dest (elpaish-build-package recipe 'snapshot out-dir)))
           (should dest)
           (should (string-suffix-p ".tar" dest))
           (let ((members (process-lines "tar" "-tf" dest)))
             ;; Raw source org file should be preserved
             (should (seq-some (lambda (m) (string-suffix-p "manual.org" m)) members))
             ;; No Info manual or dir index should be generated
             (should-not (seq-some (lambda (m) (string-suffix-p "manual.info" m)) members))
             (should-not (seq-some (lambda (m) (string-suffix-p "/dir" m)) members)))))))))

(ert-deftest elpaish-test-tar-package-info-generation-opt-in-file ()
  "Test opt-in Info manual generation for a specific file, preserving other Org files."
  (elpaish-test-with-temp-env
   (let ((pkg-dir (expand-file-name "infopkg" temp-dir))
         (out-dir (expand-file-name "snapshot" elpaish-output-dir)))
     (make-directory (expand-file-name "docs" pkg-dir) t)
     (with-temp-file (expand-file-name "infopkg.el" pkg-dir)
       (insert ";;; infopkg.el --- Info Pkg -*- lexical-binding: t; -*-\n")
       (insert ";;; Version: 1.0.0\n")
       (insert ";;; URL: https://example.com/infopkg\n")
       (insert ";;; Commentary:\n;; Info package commentary.\n")
       (insert ";;; Code:\n(defun infopkg-fn () t)\n(provide 'infopkg)\n;;; infopkg.el ends here\n"))
     (with-temp-file (expand-file-name "README.org" pkg-dir)
       (insert "#+title: Infopkg Readme\n* Readme\nProject readme.\n"))
     (with-temp-file (expand-file-name "docs/manual.org" pkg-dir)
       (insert "#+title: Infopkg Manual\n* Overview\nThis is the Infopkg user documentation.\n"))
     (let* ((elpaish-registry (make-hash-table :test 'equal))
            (recipe (elpaish-register-package
                     'infopkg pkg-dir
                     :files '("infopkg.el" "README.org" "docs/manual.org")
                     :info-files "docs/manual.org"
                     :preflight-skip t)))
       (cl-letf (((symbol-function 'elpaish-derive-version) (lambda (&rest _) "1.0.0")))
         (let ((dest (elpaish-build-package recipe 'snapshot out-dir)))
           (should dest)
           (should (string-suffix-p ".tar" dest))
           (should (file-exists-p dest))
           (let ((members (process-lines "tar" "-tf" dest)))
             ;; Should contain generated Info manual and merged dir file
             (should (seq-some (lambda (m) (string-suffix-p "manual.info" m)) members))
             (should (seq-some (lambda (m) (string-suffix-p "/dir" m)) members))
             ;; Should NOT bundle converted source manual.org
             (should-not (seq-some (lambda (m) (string-suffix-p "manual.org" m)) members))
             ;; README.org was not targeted and should remain as-is in the tarball
             (should (seq-some (lambda (m) (string-suffix-p "README.org" m)) members)))
           ;; Upstream repo directory should remain completely untouched
           (should (file-exists-p (expand-file-name "docs/manual.org" pkg-dir)))
           (should-not (file-exists-p (expand-file-name "docs/manual.texi" pkg-dir)))
           (should-not (file-exists-p (expand-file-name "docs/manual.info" pkg-dir)))))))))

(ert-deftest elpaish-test-tar-package-info-generation-opt-in-list ()
  "Test opt-in Info manual generation when a list of files is specified."
  (elpaish-test-with-temp-env
   (let ((pkg-dir (expand-file-name "infolistpkg" temp-dir))
         (out-dir (expand-file-name "snapshot" elpaish-output-dir)))
     (make-directory (expand-file-name "docs" pkg-dir) t)
     (with-temp-file (expand-file-name "infolistpkg.el" pkg-dir)
       (insert ";;; infolistpkg.el --- Info List Pkg -*- lexical-binding: t; -*-\n")
       (insert ";;; Version: 1.0.0\n")
       (insert ";;; URL: https://example.com/infolist\n")
       (insert ";;; Commentary:\n;; Commentary.\n")
       (insert ";;; Code:\n(defun infolistpkg-fn () t)\n(provide 'infolistpkg)\n;;; infolistpkg.el ends here\n"))
     (with-temp-file (expand-file-name "docs/manual.org" pkg-dir)
       (insert "#+title: Infolist Manual\n* Overview\nManual.\n"))
     (let* ((elpaish-registry (make-hash-table :test 'equal))
            (recipe (elpaish-register-package
                     'infolistpkg pkg-dir
                     :files '("infolistpkg.el" "docs/manual.org")
                     :info-files '("docs/manual.org")
                     :preflight-skip t)))
       (cl-letf (((symbol-function 'elpaish-derive-version) (lambda (&rest _) "1.0.0")))
         (let ((dest (elpaish-build-package recipe 'snapshot out-dir)))
           (should dest)
           (should (string-suffix-p ".tar" dest))
           (let ((members (process-lines "tar" "-tf" dest)))
             (should (seq-some (lambda (m) (string-suffix-p "manual.info" m)) members))
             (should (seq-some (lambda (m) (string-suffix-p "/dir" m)) members))
             (should-not (seq-some (lambda (m) (string-suffix-p "manual.org" m)) members)))))))))

(ert-deftest elpaish-test-tar-package-info-skip ()
  "Test :info-skip t suppresses Info manual generation even if :info-files is set."
  (elpaish-test-with-temp-env
   (let ((pkg-dir (expand-file-name "skipinfopkg" temp-dir))
         (out-dir (expand-file-name "snapshot" elpaish-output-dir)))
     (make-directory (expand-file-name "docs" pkg-dir) t)
     (with-temp-file (expand-file-name "skipinfopkg.el" pkg-dir)
       (insert ";;; skipinfopkg.el --- Skip Info Pkg -*- lexical-binding: t; -*-\n")
       (insert ";;; Version: 1.0.0\n")
       (insert ";;; URL: https://example.com/skipinfo\n")
       (insert ";;; Commentary:\n;; Skip Info commentary.\n")
       (insert ";;; Code:\n(defun skipinfopkg-fn () t)\n(provide 'skipinfopkg)\n;;; skipinfopkg.el ends here\n"))
     (with-temp-file (expand-file-name "docs/manual.org" pkg-dir)
       (insert "#+title: Skip Infopkg Manual\n* Overview\nRaw Org manual.\n"))
     (let* ((elpaish-registry (make-hash-table :test 'equal))
            (recipe (elpaish-register-package
                     'skipinfopkg pkg-dir
                     :files '("skipinfopkg.el" "docs/manual.org")
                     :info-files "docs/manual.org"
                     :info-skip t
                     :preflight-skip t)))
       (cl-letf (((symbol-function 'elpaish-derive-version) (lambda (&rest _) "1.0.0")))
         (let ((dest (elpaish-build-package recipe 'snapshot out-dir)))
           (should dest)
           (should (string-suffix-p ".tar" dest))
           (let ((members (process-lines "tar" "-tf" dest)))
             ;; Raw source org file should be preserved
             (should (seq-some (lambda (m) (string-suffix-p "manual.org" m)) members))
             ;; Neither manual.info nor dir should be generated
             (should-not (seq-some (lambda (m) (string-suffix-p "manual.info" m)) members))
             (should-not (seq-some (lambda (m) (string-suffix-p "/dir" m)) members)))))))))

(ert-deftest elpaish-test-tar-package-info-global-disable ()
  "Test elpaish-generate-info-manuals nil globally suppresses Info manual generation."
  (elpaish-test-with-temp-env
   (let ((pkg-dir (expand-file-name "globaldispkg" temp-dir))
         (out-dir (expand-file-name "snapshot" elpaish-output-dir))
         (elpaish-generate-info-manuals nil))
     (make-directory (expand-file-name "docs" pkg-dir) t)
     (with-temp-file (expand-file-name "globaldispkg.el" pkg-dir)
       (insert ";;; globaldispkg.el --- Global Dis Pkg -*- lexical-binding: t; -*-\n")
       (insert ";;; Version: 1.0.0\n")
       (insert ";;; URL: https://example.com/globaldis\n")
       (insert ";;; Commentary:\n;; Commentary.\n")
       (insert ";;; Code:\n(defun globaldispkg-fn () t)\n(provide 'globaldispkg)\n;;; globaldispkg.el ends here\n"))
     (with-temp-file (expand-file-name "docs/manual.org" pkg-dir)
       (insert "#+title: Global Disable Manual\n* Overview\nOrg manual.\n"))
     (let* ((elpaish-registry (make-hash-table :test 'equal))
            (recipe (elpaish-register-package
                     'globaldispkg pkg-dir
                     :files '("globaldispkg.el" "docs/manual.org")
                     :info-files "docs/manual.org"
                     :preflight-skip t)))
       (cl-letf (((symbol-function 'elpaish-derive-version) (lambda (&rest _) "1.0.0")))
         (let ((dest (elpaish-build-package recipe 'snapshot out-dir)))
           (should dest)
           (should (string-suffix-p ".tar" dest))
           (let ((members (process-lines "tar" "-tf" dest)))
             (should (seq-some (lambda (m) (string-suffix-p "manual.org" m)) members))
             (should-not (seq-some (lambda (m) (string-suffix-p "manual.info" m)) members))
             (should-not (seq-some (lambda (m) (string-suffix-p "/dir" m)) members)))))))))

(ert-deftest elpaish-test-tar-package-texinfo-missing-fallback ()
  "Test graceful degradation when makeinfo/install-info executables are missing."
  (elpaish-test-with-temp-env
   (let ((pkg-dir (expand-file-name "missingtexipkg" temp-dir))
         (out-dir (expand-file-name "snapshot" elpaish-output-dir))
         (elpaish--texinfo-warned nil))
     (make-directory (expand-file-name "docs" pkg-dir) t)
     (with-temp-file (expand-file-name "missingtexipkg.el" pkg-dir)
       (insert ";;; missingtexipkg.el --- Missing Texi -*- lexical-binding: t; -*-\n")
       (insert ";;; Version: 1.0.0\n")
       (insert ";;; URL: https://example.com/missingtexi\n")
       (insert ";;; Commentary:\n;; Commentary.\n")
       (insert ";;; Code:\n(defun missingtexipkg-fn () t)\n(provide 'missingtexipkg)\n;;; missingtexipkg.el ends here\n"))
     (with-temp-file (expand-file-name "docs/manual.org" pkg-dir)
       (insert "#+title: Missing Texi Manual\n* Overview\nOrg manual.\n"))
     (let* ((elpaish-registry (make-hash-table :test 'equal))
            (recipe (elpaish-register-package
                     'missingtexipkg pkg-dir
                     :files '("missingtexipkg.el" "docs/manual.org")
                     :info-files "docs/manual.org"
                     :preflight-skip t)))
       (cl-letf (((symbol-function 'elpaish-derive-version) (lambda (&rest _) "1.0.0"))
                 ((symbol-function 'elpaish--texinfo-available-p) (lambda () nil)))
         (let ((dest (elpaish-build-package recipe 'snapshot out-dir)))
           (should dest)
           (should (string-suffix-p ".tar" dest))
           (should elpaish--texinfo-warned)
           (let ((members (process-lines "tar" "-tf" dest)))
             (should (seq-some (lambda (m) (string-suffix-p "manual.org" m)) members))
             (should-not (seq-some (lambda (m) (string-suffix-p "manual.info" m)) members))
             (should-not (seq-some (lambda (m) (string-suffix-p "/dir" m)) members)))))))))

(ert-deftest elpaish-test-async-error-p ()
  "Test `elpaish-async-error-p' predicate."
  (should (elpaish-async-error-p '(:error (error "failure") :target local)))
  (should (elpaish-async-error-p '(:error "raw-error")))
  (should-not (elpaish-async-error-p nil))
  (should-not (elpaish-async-error-p '(:ok "success")))
  (should-not (elpaish-async-error-p "/path/to/artifact.tar")))

(ert-deftest elpaish-test-async-mapcar-synchronous-fallback ()
  "Test `elpaish-async-mapcar' collecting items and wrapping signaled errors."
  (let ((items '(1 2 "bad" 4)))
    (let ((results (elpaish-async-mapcar
                    (lambda (x)
                      (if (stringp x)
                          (error "not a number: %s" x)
                        (* x 10)))
                    items)))
      (should (equal (nth 0 results) 10))
      (should (equal (nth 1 results) 20))
      (should (elpaish-async-error-p (nth 2 results)))
      (should (equal (nth 3 results) 40)))))

(ert-deftest elpaish-test-warm-gpg-agent ()
  "Test `elpaish--warm-gpg-agent' execution safety."
  (let ((elpaish-sign-packages nil))
    (should-not (elpaish--warm-gpg-agent)))
  (let ((elpaish-sign-packages t))
    (should (member (elpaish--warm-gpg-agent) '(0 nil 1)))))

(ert-deftest elpaish-test-archive-contents-deterministic-sorting ()
  "Test that `archive-contents' generates alphabetically sorted entries."
  (elpaish-test-with-temp-env
   (let* ((out-dir (expand-file-name "snapshot" elpaish-output-dir))
          (pkg-z-dir (expand-file-name "z-pkg" temp-dir))
          (pkg-a-dir (expand-file-name "a-pkg" temp-dir))
          (pkg-m-dir (expand-file-name "m-pkg" temp-dir)))
     (make-directory out-dir t)
     (make-directory pkg-z-dir t)
     (make-directory pkg-a-dir t)
     (make-directory pkg-m-dir t)
     (with-temp-file (expand-file-name "z-pkg.el" pkg-z-dir)
       (insert ";;; z-pkg.el --- Z -*- lexical-binding: t; -*-\n;; Version: 1.0.0\n(provide 'z-pkg)\n"))
     (with-temp-file (expand-file-name "a-pkg.el" pkg-a-dir)
       (insert ";;; a-pkg.el --- A -*- lexical-binding: t; -*-\n;; Version: 1.0.0\n(provide 'a-pkg)\n"))
     (with-temp-file (expand-file-name "m-pkg.el" pkg-m-dir)
       (insert ";;; m-pkg.el --- M -*- lexical-binding: t; -*-\n;; Version: 1.0.0\n(provide 'm-pkg)\n"))
     (let ((elpaish-registry (make-hash-table :test 'equal))
           (elpaish-sign-packages nil))
       (elpaish-register-package 'z-pkg pkg-z-dir :preflight-skip t)
       (elpaish-register-package 'a-pkg pkg-a-dir :preflight-skip t)
       (elpaish-register-package 'm-pkg pkg-m-dir :preflight-skip t)
       (setf (elpaish-recipe-version-for-stream (gethash "z-pkg" elpaish-registry) 'snapshot) "1.0.0")
       (setf (elpaish-recipe-version-for-stream (gethash "a-pkg" elpaish-registry) 'snapshot) "1.0.0")
       (setf (elpaish-recipe-version-for-stream (gethash "m-pkg" elpaish-registry) 'snapshot) "1.0.0")
       (elpaish-generate-archive-contents 'snapshot out-dir)
       (let* ((archive-file (expand-file-name "archive-contents" out-dir))
              (contents (with-temp-buffer
                          (insert-file-contents archive-file)
                          (read (current-buffer))))
              (entries (cdr contents))
              (names (mapcar #'car entries)))
         (should (equal names '(a-pkg m-pkg z-pkg))))))))

(ert-deftest elpaish-test-gnupg-dir-resolution ()
  "Test that `elpaish--gnupg-dir' respects GNUPGHOME without appending .gnupg."
  (let ((process-environment (cons "GNUPGHOME=/custom/gpg/home" process-environment)))
    (should (equal (elpaish--gnupg-dir) (expand-file-name "/custom/gpg/home"))))
  (let ((process-environment (cons "GNUPGHOME=" (cons "HOME=/tmp/fakehome" process-environment))))
    (should (equal (elpaish--gnupg-dir) (expand-file-name ".gnupg" "/tmp/fakehome")))))

(ert-deftest elpaish-test-build-all-async-failure-quarantine ()
  "Test that `elpaish-build-all' quarantines packages that fail in async worker."
  (elpaish-test-with-temp-env
   (let* ((pkg1-dir (expand-file-name "pkg1" temp-dir))
          (pkg2-dir (expand-file-name "pkg2" temp-dir)))
     (make-directory pkg1-dir t)
     (make-directory pkg2-dir t)
     (with-temp-file (expand-file-name "pkg1.el" pkg1-dir)
       (insert ";;; pkg1.el --- Pkg 1 -*- lexical-binding: t; -*-\n;; Version: 1.0.0\n(provide 'pkg1)\n"))
     (with-temp-file (expand-file-name "pkg2.el" pkg2-dir)
       (insert ";;; pkg2.el --- Pkg 2 -*- lexical-binding: t; -*-\n;; Version: 1.0.0\n(provide 'pkg2)\n"))
     (let ((elpaish-registry (make-hash-table :test 'equal))
           (elpaish-sign-packages nil)
           (elpaish-run-preflight nil))
       (elpaish-register-package 'pkg1 pkg1-dir :preflight-skip t)
       (elpaish-register-package 'pkg2 pkg2-dir :preflight-skip t)
       (cl-letf (((symbol-function 'elpaish-build-package)
                  (lambda (rec stream dir)
                    (if (equal (elpaish-recipe-name rec) "pkg2")
                        (error "Simulated async worker build failure for %s" (elpaish-recipe-name rec))
                      (expand-file-name "pkg1-1.0.0.tar" dir)))))
         (should-error (elpaish-build-all 'snapshot elpaish-output-dir)))))))

(ert-deftest elpaish-test-hidden-package-website ()
  "Hidden recipes remain registered and built, but omitted from catalogs."
  (elpaish-test-with-temp-env
   (let* ((snap-dir (expand-file-name "snapshot" elpaish-output-dir))
          (hidden (elpaish-register-package 'hidden-pkg temp-dir :hidden t))
          (visible (elpaish-register-package 'visible-pkg temp-dir))
          (hidden-art (expand-file-name "hidden-pkg-1.0.0.el" snap-dir))
          (visible-art (expand-file-name "visible-pkg-1.0.0.el" snap-dir)))
     (make-directory snap-dir t)
     (with-temp-file hidden-art (insert ";; hidden\n"))
     (with-temp-file visible-art (insert ";; visible\n"))
     (setf (elpaish-recipe-built-versions hidden) '((snapshot . "1.0.0"))
           (elpaish-recipe-built-type hidden) 'single
           (elpaish-recipe-built-versions visible) '((snapshot . "1.0.0"))
           (elpaish-recipe-built-type visible) 'single)
     (should (elpaish-recipe-hidden hidden))
     (should-not (elpaish-website--package-rows hidden 'snapshot snap-dir))
     (should (elpaish-website--package-rows visible 'snapshot snap-dir))
     (elpaish-generate-archive-contents 'snapshot snap-dir)
     (with-temp-buffer
       (insert-file-contents (expand-file-name "archive-contents" snap-dir))
       (should (search-forward "hidden-pkg" nil t))
       (goto-char (point-min))
       (should (search-forward "visible-pkg" nil t)))
     (elpaish-generate-stream-index 'snapshot)
     (with-temp-buffer
       (insert-file-contents (expand-file-name "snapshot/index.html" elpaish-output-dir))
       (should (search-forward "visible-pkg" nil t))
       (goto-char (point-min))
       (should-not (search-forward "hidden-pkg" nil t)))
     (should (eq hidden (gethash "hidden-pkg" elpaish-registry)))
     (should (eq visible (gethash "visible-pkg" elpaish-registry))))))

(ert-deftest elpaish-test-collection-visibility-hides-all-hidden ()
  "Non-default collections with only hidden built packages stay hidden."
  (elpaish-test-with-temp-env
   (let* ((elpaish-website-special-collections nil)
          (eaf-dir (expand-file-name "eaf" elpaish-output-dir))
          (hidden (elpaish-register-package 'eaf-hidden temp-dir
                                            :hidden t :streams '(eaf))))
     (make-directory eaf-dir t)
     (with-temp-file (expand-file-name "eaf-hidden-1.0.0.el" eaf-dir)
       (insert ";; hidden\n"))
     (setf (elpaish-recipe-built-versions hidden) '((eaf . "1.0.0"))
           (elpaish-recipe-streams hidden) '(eaf))
     (should-not (elpaish-website--collection-visible-p 'eaf elpaish-output-dir))
     (let ((visible (elpaish-register-package 'eaf-visible temp-dir
                                              :streams '(eaf))))
       (setf (elpaish-recipe-built-versions visible) '((eaf . "1.0.0"))
             (elpaish-recipe-streams visible) '(eaf))
       (should (elpaish-website--collection-visible-p 'eaf elpaish-output-dir))))))

(ert-deftest elpaish-test-resolve-signing-policy ()
  "Test `elpaish--resolve-signing-p' for explicit and auto policies."
  (should-not (elpaish--resolve-signing-p nil))
  (should (eq (elpaish--resolve-signing-p t) t))
  (cl-letf (((symbol-function 'executable-find) (lambda (_) "/usr/bin/gpg"))
            ((symbol-function 'elpaish--get-signing-key) (lambda () "ABCD1234")))
    (should (eq (elpaish--resolve-signing-p 'auto) t))
    (should (eq (elpaish--resolve-signing-p 'if-possible) t)))
  (cl-letf (((symbol-function 'executable-find) (lambda (_) nil))
            ((symbol-function 'elpaish--get-signing-key) (lambda () "ABCD1234")))
    (should-not (elpaish--resolve-signing-p 'auto)))
  (cl-letf (((symbol-function 'executable-find) (lambda (_) "/usr/bin/gpg"))
            ((symbol-function 'elpaish--get-signing-key) (lambda () nil)))
    (should-not (elpaish--resolve-signing-p 'auto))))

(ert-deftest elpaish-test-server-sync-build-and-serve ()
  "Test `elpaish-test-server' builds packages and starts `web-server'."
  (let* ((tmp (make-temp-file "elpaish-test-srv-" t))
         (repo-dir (expand-file-name "repo" tmp))
         (out-dir (expand-file-name "public" tmp))
         (pkg-file (expand-file-name "packages.el" tmp))
         (elpaish-registry (make-hash-table :test 'equal))
         (elpaish-server-process nil)
         (callback-res nil))
    (unwind-protect
        (progn
          (make-directory repo-dir t)
          (with-temp-file (expand-file-name "srvpkg.el" repo-dir)
            (insert ";;; srvpkg.el --- Test server package -*- lexical-binding: t; -*-\n"
                    ";; Version: 0.1.0\n"
                    "(provide 'srvpkg)\n"
                    ";;; srvpkg.el ends here\n"))
          (let ((default-directory repo-dir))
            (call-process "git" nil nil nil "init" "-b" "main")
            (call-process "git" nil nil nil "config" "user.email" "test@example.com")
            (call-process "git" nil nil nil "config" "user.name" "Test User")
            (call-process "git" nil nil nil "add" "srvpkg.el")
            (call-process "git" nil nil nil "commit" "-m" "Initial commit"))
          (with-temp-file pkg-file
            (insert (format "(elpaish-register-package 'srvpkg %S :branch \"main\" :preflight-skip t)\n"
                            repo-dir)))
          (let ((res (elpaish-test-server
                      :port 0
                      :output-dir out-dir
                      :mode 'snapshot
                      :sign nil
                      :sync t
                      :packages-files (list pkg-file)
                      :callback (lambda (r) (setq callback-res r)))))
            (should (elpaish-server-running-p))
            (should (equal res callback-res))
            (should (eq (plist-get res :status) 'ok))
            (should (= (plist-get res :packages) 1))
            (should (string-prefix-p "http://127.0.0.1:" (elpaish-test-server-url 'snapshot)))
            (should (string-suffix-p "/snapshot/" (elpaish-test-server-url 'snapshot)))
            (should (file-exists-p (expand-file-name "snapshot/archive-contents" out-dir)))))
      (elpaish-stop-server)
      (when (file-directory-p tmp)
        (delete-directory tmp t)))))

(ert-deftest elpaish-test-server-sprite-delegation ()
  "Test `elpaish-test-server' delegates rebuild to `sprite-fleet' when available."
  (let* ((tmp (make-temp-file "elpaish-test-sprite-" t))
         (out-dir (expand-file-name "public" tmp))
         (elpaish-server-process nil)
         (captured-form nil)
         (captured-args nil)
         (fake-future (list :fake-future t))
         (callback-res nil))
    (unwind-protect
        (cl-letf (((symbol-function 'require)
                   (lambda (feature &optional _filename _noerror)
                     (memq feature '(sprite sprite-fleet sprite-future elpaish-recipes))))
                  ((symbol-function 'sprite-fleet-mapcar)
                   (lambda (form items &rest args)
                     (setq captured-form form
                           captured-args (list :items items :args args))
                     fake-future))
                  ((symbol-function 'sprite-future-then)
                   (lambda (future cb)
                     (should (eq future fake-future))
                     (funcall cb (list (list :status 'ok :packages 3)))))
                  ((symbol-function 'elpaish--resolve-signing-p) (lambda (_) nil)))
          (let ((res (elpaish-test-server
                      :port 0
                      :output-dir out-dir
                      :mode 'snapshot
                      :sign 'auto
                      :sprite t
                      :callback (lambda (r) (setq callback-res r)))))
            (should (eq res fake-future))
            (should (elpaish-server-running-p))
            (should (consp captured-form))
            (should (equal (plist-get captured-args :items) '(t)))
            (should (eq (plist-get (plist-get captured-args :args) :async) t))
            (should (= (plist-get (plist-get captured-args :args) :fleet-size) 1))
            (should (equal callback-res '(:status ok :packages 3)))))
      (elpaish-stop-server)
      (when (file-directory-p tmp)
        (delete-directory tmp t)))))

(ert-deftest elpaish-test-async-build-package-in-sprite-delegation ()
  "Test `elpaish-async-build-package-in-sprite' delegates to `sprite-fleet-mapcar'."
  (let* ((captured-form nil)
         (captured-args nil)
         (fake-future (list :fake-fleet-future t))
         (settled-res nil)
         (dummy-result (list :status :ok :pkg 'pkg-one :artifact "/tmp/pkg-one-1.0.tar")))
    (cl-letf (((symbol-function 'require)
               (lambda (feature &optional _filename _noerror)
                 (memq feature '(sprite sprite-fleet sprite-future map elpaish elpaish-recipes elpaish-async))))
              ((symbol-function 'sprite-fleet-mapcar)
               (lambda (form items &rest args)
                 (setq captured-form form
                       captured-args (list :items items :args args))
                 fake-future))
              ((symbol-function 'sprite-future-then)
               (lambda (future on-resolve &optional _on-reject)
                 (should (eq future fake-future))
                 (setq settled-res (funcall on-resolve (list dummy-result)))
                 (list :chained-future settled-res))))
      (let ((res (elpaish-async-build-package-in-sprite 'pkg-one :stream 'snapshot :staging-dir "/tmp/staging")))
        (should (consp res))
        (should (consp captured-form))
        (should (equal (plist-get captured-args :items) '(t)))
        (should (eq (plist-get (plist-get captured-args :args) :async) t))
        (should (= (plist-get (plist-get captured-args :args) :fleet-size) 1))
        (should (equal settled-res dummy-result))))))

(ert-deftest elpaish-test-async-build-package-in-sprite-error-handling ()
  "Test `elpaish-async-build-package-in-sprite' handles preflight and sprite errors."
  (let* ((fake-future (list :fake-fleet-future t))
         (settled-res nil)
         (worker-error (list :error '(error "Worker timeout") :target 'fleet)))
    ;; Test worker sprite crash/timeout translation
    (cl-letf (((symbol-function 'require)
               (lambda (feature &optional _filename _noerror)
                 (memq feature '(sprite sprite-fleet sprite-future map elpaish elpaish-recipes elpaish-async))))
              ((symbol-function 'sprite-fleet-mapcar)
               (lambda (&rest _) fake-future))
              ((symbol-function 'sprite-future-then)
               (lambda (future on-resolve &optional _on-reject)
                 (setq settled-res (funcall on-resolve (list worker-error)))
                 (list :chained-future settled-res))))
      (elpaish-async-build-package-in-sprite 'pkg-err)
      (should (eq (plist-get settled-res :status) :failed))
      (should (eq (plist-get settled-res :stage) :sprite-dispatch))
      (should (equal (plist-get settled-res :pkg) 'pkg-err))
      (should (string-search "Worker timeout" (plist-get settled-res :error))))))

(defun elpaish-test--reject-fleet (form-value fallback &optional choice)
  "Run a build whose fleet rejects; return (RESULT PROMPTED FALLBACK-AFTER).
FORM-VALUE is the build form, FALLBACK the policy and CHOICE the key pressed."
  (let ((fleet-future (list :fake-fleet-future t))
        (elpaish-async-local-fallback fallback)
        (noninteractive (null choice))
        (prompted nil)
        (settled nil))
    (cl-letf (((symbol-function 'require)
               (lambda (feature &optional _filename _noerror)
                 (memq feature '(sprite sprite-fleet sprite-future map elpaish elpaish-recipes elpaish-async))))
              ((symbol-function 'elpaish-async--build-package-form)
               (lambda (&rest _) form-value))
              ((symbol-function 'sprite-fleet-mapcar) (lambda (&rest _) fleet-future))
              ((symbol-function 'sprite-future-then)
               (lambda (_future _on-resolve &optional on-reject)
                 (setq settled (funcall on-reject "No available sprites"))
                 (list :chained settled)))
              ((symbol-function 'read-multiple-choice)
               (lambda (&rest _) (setq prompted t) (list choice)))
              ((symbol-function 'message) #'ignore))
      (elpaish-async-build-package-in-sprite 'pkg-one)
      (list settled prompted elpaish-async-local-fallback))))

(ert-deftest elpaish-test-async-fallback-asks-and-builds-on-yes ()
  (let ((res (elpaish-test--reject-fleet '(quote (:status :ok :pkg pkg-one)) 'ask ?y)))
    (should (equal (car res) '(:status :ok :pkg pkg-one)))
    (should (nth 1 res))
    (should (eq (nth 2 res) 'ask))))

(ert-deftest elpaish-test-async-fallback-declined-fails-without-building ()
  (let ((res (elpaish-test--reject-fleet '(error "must not run") 'ask ?n)))
    (should (eq (plist-get (car res) :status) :failed))
    (should (eq (plist-get (car res) :stage) :sprite-dispatch))
    (should (string-search "not permitted" (plist-get (car res) :error)))
    (should (nth 1 res))))

(ert-deftest elpaish-test-async-fallback-always-choice-sticks ()
  (let ((res (elpaish-test--reject-fleet '(quote (:status :ok :pkg pkg-one)) 'ask ?a)))
    (should (equal (car res) '(:status :ok :pkg pkg-one)))
    (should (eq (nth 2 res) 'always))))

(ert-deftest elpaish-test-async-fallback-policy-skips-prompt ()
  (let ((always (elpaish-test--reject-fleet '(quote (:status :ok :pkg pkg-one)) 'always ?n))
        (never (elpaish-test--reject-fleet '(error "must not run") 'never ?y)))
    (should (equal (car always) '(:status :ok :pkg pkg-one)))
    (should-not (nth 1 always))
    (should (eq (plist-get (car never) :status) :failed))
    (should-not (nth 1 never))))

(ert-deftest elpaish-test-async-fallback-noninteractive-ask-fails ()
  "Without a user to consent, `ask' fails the build instead of building."
  (let ((res (elpaish-test--reject-fleet '(error "must not run") 'ask nil)))
    (should (eq (plist-get (car res) :status) :failed))
    (should (eq (plist-get (car res) :stage) :sprite-dispatch))
    (should-not (nth 1 res))))

(ert-deftest elpaish-test-async-local-fallback-reports-build-errors ()
  "A failing local fallback build yields a failed result, not a signal."
  (let ((res (elpaish-test--reject-fleet '(error "compile exploded") 'always)))
    (should (eq (plist-get (car res) :status) :failed))
    (should (eq (plist-get (car res) :stage) :local-fallback))
    (should (equal (plist-get (car res) :pkg) 'pkg-one))
    (should (string-search "compile exploded" (plist-get (car res) :error)))))

(ert-deftest elpaish-test-async-build-package-form-execution ()
  "Test execution of the form generated by `elpaish-async--build-package-form'."
  (elpaish-test-with-temp-env
   (let* ((repo (expand-file-name "repo" temp-dir))
          (staging-dir (expand-file-name "staging" temp-dir))
          (elpaish-registry (make-hash-table :test 'equal)))
     (elpaish-test-create-dummy-pkg repo "pkg-form" "1.0" "Form Test Package")
     (elpaish-register-package 'pkg-form repo :preflight-skip t)
     (let* ((form (elpaish-async--build-package-form 'pkg-form 'snapshot staging-dir load-path nil))
            (res (eval form t)))
       (should (eq (plist-get res :status) :ok))
       (should (eq (plist-get res :pkg) 'pkg-form))
       (should (file-exists-p (plist-get res :artifact)))))))

(ert-deftest elpaish-test-server-upgrade-overrides-archives ()
  "Test `elpaish-test-server-upgrade' prepends local test server archive."
  (let ((elpaish-server-process nil))
    (should-error (elpaish-test-server-upgrade 'pkg-a) :type 'user-error))
  (let* ((elpaish-server-process nil)
         (package-archives '(("melpa" . "https://melpa.org/packages/")))
         (package-archive-priorities '(("melpa" . 100)))
         (seen-archives nil)
         (seen-priorities nil)
         (seen-args nil))
    (cl-letf (((symbol-function 'elpaish-server-running-p) (lambda (&optional _) t))
              ((symbol-function 'elpaish--server-port) (lambda (&optional _) 19001))
              ((symbol-function 'arch-elp-upgrade-packages)
               (lambda (&rest args)
                 (setq seen-archives package-archives
                       seen-priorities package-archive-priorities
                       seen-args args))))
      (elpaish-test-server-upgrade 'pkg-a :sync t)
      (should (equal (car seen-archives)
                     '("elpaish-local" . "http://127.0.0.1:19001/snapshot/")))
      (should (equal (cadr seen-archives)
                     '("melpa" . "https://melpa.org/packages/")))
      (should (= (cdr (assoc "elpaish-local" seen-priorities)) 1000))
      (should (equal seen-args '(pkg-a :sync t))))))

(ert-deftest elpaish-test-build-all-non-blocking-interactive ()
  "Test `elpaish-build-all' runs asynchronously in interactive mode and with :async t."
  (elpaish-test-with-temp-env
   (let ((pkg-dir (expand-file-name "async-pkg" temp-dir)))
     (elpaish-test-create-dummy-pkg pkg-dir "async-pkg" "1.0.0" "Async Test")
     (elpaish-register-package 'async-pkg pkg-dir :preflight-skip t)
     ;; Interactive call returns a running thread
     (let* ((noninteractive nil)
            (thread (call-interactively #'elpaish-build-all)))
       (should (threadp thread))
       (thread-join thread)
       (should (file-exists-p (expand-file-name "snapshot/archive-contents" elpaish-output-dir))))
     ;; Alias elpaish-build-repository with :async t returns thread
     (let ((thread (elpaish-build-repository :async t)))
       (should (threadp thread))
       (thread-join thread))
     ;; Synchronous build with :async nil returns target-root and not a thread
     (let ((res (elpaish-build-all :async nil)))
       (should-not (threadp res))
       (should (stringp res))))))

(ert-deftest elpaish-test-async-build-package-in-sprite-structured-failure ()
  "Test `elpaish-async-build-package-in-sprite' preserves structured worker failures."
  (let* ((fake-future (list :fake-fleet-future t))
         (settled-res nil)
         (worker-failure (list :status :failed
                               :pkg 'builder
                               :stage :preflight
                               :error "Preflight quarantine (error: ERT test 'foo' failed)"
                               :log "Build failed for builder")))
    (cl-letf (((symbol-function 'require)
               (lambda (feature &optional _filename _noerror)
                 (memq feature '(sprite sprite-fleet sprite-future map elpaish elpaish-recipes elpaish-async))))
              ((symbol-function 'sprite-fleet-mapcar)
               (lambda (&rest _) fake-future))
              ((symbol-function 'sprite-future-then)
               (lambda (_future on-resolve &optional _on-reject)
                 (setq settled-res (funcall on-resolve (list worker-failure)))
                 (list :chained-future settled-res))))
      (elpaish-async-build-package-in-sprite 'builder)
      (should (equal settled-res worker-failure)))))

(ert-deftest elpaish-test-async-build-package-form-reloads-stale-elpaish-and-clears-cache ()
  "Test worker form reloads updated ELPAish libraries and clears preflight cache."
  (elpaish-test-with-temp-env
   (let* ((dir1 (expand-file-name "elpaish-dir-1" temp-dir))
          (dir2 (expand-file-name "elpaish-dir-2" temp-dir))
          (repo (expand-file-name "repo" temp-dir))
          (staging-dir (expand-file-name "staging" temp-dir))
          (elpaish-registry (make-hash-table :test 'equal))
          (elpaish--preflight-cache (make-hash-table :test 'equal))
          (elpaish--preflight-diagnostics (make-hash-table :test 'equal))
          (elpaish-async--worker-loaded-files nil)
          (load-path (copy-sequence load-path))
          (orig-load (symbol-function 'load))
          (loaded-targets nil)
          (seen-cache-val nil)
          (seen-diag-val nil))
     (dolist (d (list dir1 dir2))
       (make-directory d t)
       (dolist (lib '("elpaish.el" "elpaish-recipes.el" "elpaish-check.el"))
         (with-temp-file (expand-file-name lib d) (insert ";; stub\n"))))
     (elpaish-test-create-dummy-pkg repo "pkg-form" "1.0" "Form Test Package")
     (elpaish-register-package 'pkg-form repo :preflight-skip t)
     (cl-letf (((symbol-function 'load)
                (lambda (file &optional noerror nomessage nosuffix must-suffix)
                  (if (or (string-prefix-p dir1 file) (string-prefix-p dir2 file))
                      (progn (push file loaded-targets) t)
                    (funcall orig-load file noerror nomessage nosuffix must-suffix))))
               ((symbol-function 'elpaish-build-package)
                (lambda (_rec _stream out-dir)
                  (setq seen-cache-val (map-elt elpaish--preflight-cache "pkg-form" 'not-found)
                        seen-diag-val (map-elt elpaish--preflight-diagnostics "pkg-form"))
                  (let ((art (expand-file-name "pkg-form-1.0.el" out-dir)))
                    (make-directory out-dir t)
                    (with-temp-file art (insert ";; ok\n"))
                    art))))
       ;; Seed stale preflight quarantine entries before first build
       (setf (map-elt elpaish--preflight-cache "pkg-form") nil)
       (setf (map-elt elpaish--preflight-diagnostics "pkg-form") '("old error"))
       (let ((res1 (eval (elpaish-async--build-package-form 'pkg-form 'snapshot staging-dir nil dir1) t)))
         (should (eq (plist-get res1 :status) :ok))
         (should (eq seen-cache-val 'not-found))
         (should (null seen-diag-val))
         (should (= (length loaded-targets) 3))
         (should (string-prefix-p dir1 (car loaded-targets))))
       ;; Second call with identical dir1 and mtime does not reload
       (setq loaded-targets nil)
       (eval (elpaish-async--build-package-form 'pkg-form 'snapshot staging-dir nil dir1) t)
       (should (null loaded-targets))
       ;; Switching to dir2 triggers reload from new directory
       (eval (elpaish-async--build-package-form 'pkg-form 'snapshot staging-dir nil dir2) t)
       (should (= (length loaded-targets) 3))
       (should (string-prefix-p dir2 (car loaded-targets)))))))

(ert-deftest elpaish-test-async-acquire-sprite-targets ()
  "Test `elpaish-async-acquire-sprite-targets' leases and deduplicates targets."
  (cl-letf (((symbol-function 'sprite-get-or-create-fleet)
             (lambda (count &rest _)
               (cond
                ((= count 3) '("work.0.pkg" (:s "work.1.worker-1") "work.0.pkg"))
                ((= count 2) (error "Fleet unavailable"))
                (t nil))))
            ((symbol-function 'sprite--target-name)
             (lambda (s) (if (consp s) (cadr s) s))))
    (should (equal (elpaish-async-acquire-sprite-targets 3)
                   '("work.0.pkg" "work.1.worker-1")))
    (should-not (elpaish-async-acquire-sprite-targets 2))
    (should-not (elpaish-async-acquire-sprite-targets 1))
    (should-not (elpaish-async-acquire-sprite-targets 0))
    (should-not (elpaish-async-acquire-sprite-targets -1))))

(ert-deftest elpaish-test-async-build-package-in-sprite-passes-target-and-registry ()
  "Test `:sprite' targeting and worker registry syncing in `elpaish-async'."
  (elpaish-test-with-temp-env
   (let ((captured-calls nil)
         (fake-future (list :fake-fleet-future t))
         (repo-sib (expand-file-name "repo-sib" temp-dir)))
     (elpaish-test-create-dummy-pkg repo-sib "pkg-sib" "1.0" "Sibling")
     (elpaish-register-package 'pkg-sib repo-sib :preflight-skip t)
     (cl-letf (((symbol-function 'require)
                (lambda (feature &optional _filename _noerror)
                  (memq feature '(sprite sprite-fleet sprite-future map elpaish elpaish-recipes elpaish-async))))
               ((symbol-function 'sprite-fleet-mapcar)
                (lambda (_form _items &rest args)
                  (push args captured-calls)
                  fake-future))
               ((symbol-function 'sprite-future-then)
                (lambda (_future on-resolve &optional _on-reject)
                  (funcall on-resolve (list (list :status :ok :pkg 'pkg-sib)))
                  fake-future)))
       (elpaish-async-build-package-in-sprite 'pkg-sib :sprite "work.1.worker-1" :staging-dir temp-dir)
       (should (equal (plist-get (car captured-calls) :sprites) '("work.1.worker-1")))
       (elpaish-async-build-package-in-sprite 'pkg-sib :staging-dir temp-dir)
       (should-not (plist-member (car captured-calls) :sprites)))
     ;; Verify worker form populates an empty worker registry from host recipes
     (let* ((recipes (list (map-elt elpaish-registry "pkg-sib")))
            (staging-dir (expand-file-name "staging" temp-dir))
            (worker-seen-sib nil))
       (let ((elpaish-registry (make-hash-table :test #'equal))
             (load-path (copy-sequence load-path)))
         (cl-letf (((symbol-function 'elpaish-load-packages)
                    (lambda (&rest _) (error "Should not call elpaish-load-packages when registry-recipes provided")))
                   ((symbol-function 'elpaish-build-package)
                    (lambda (rec _stream out-dir)
                      (setq worker-seen-sib (map-elt elpaish-registry "pkg-sib"))
                      (make-directory out-dir t)
                      (let ((art (expand-file-name (format "%s-1.0.el" (elpaish-recipe-name rec)) out-dir)))
                        (with-temp-file art (insert ";; ok\n"))
                        art))))
           (let ((res (eval (elpaish-async--build-package-form
                             'pkg-sib 'snapshot staging-dir nil nil recipes)
                            t)))
             (should (eq (plist-get res :status) :ok))
             (should (elpaish-recipe-p worker-seen-sib)))))))))

(ert-deftest elpaish-test-eaf-stream-canonical-and-strategy ()
  "Test registered opt-in `eaf' stream resolution and strategy lookup."
  (should (memq 'eaf (elpaish-streams)))
  (should (eq (elpaish-canonical-stream 'eaf) 'eaf))
  (should (eq (elpaish-canonical-stream 'elpaish-eaf) 'eaf))
  (should (eq (elpaish-stream-strategy 'eaf) 'snapshot))
  (should-not (elpaish-stream-default-member-p 'eaf))
  (should (elpaish-stream-default-member-p 'snapshot))
  (should (eq (elpaish-canonical-stream 'some-unknown-symbol) 'snapshot)))

(ert-deftest elpaish-test-eaf-stream-isolation ()
  "Test that `:streams' isolates `eaf' packages from default feeds."
  (elpaish-test-with-temp-env
   (let ((std-dir (expand-file-name "std-pkg" temp-dir))
         (eaf-dir (expand-file-name "eaf-pkg" temp-dir)))
     (elpaish-test-create-dummy-pkg std-dir "std-pkg" "1.0.0" "Standard Pkg")
     (elpaish-test-create-dummy-pkg eaf-dir "eaf-pkg" "1.0.0" "EAF Pkg")
     (let ((std-rec (elpaish-register-package 'std-pkg std-dir :preflight-skip t))
           (eaf-rec (elpaish-register-package 'eaf-pkg eaf-dir
                                              :streams '(eaf) :preflight-skip t)))
       (should (elpaish-recipe-allowed-in-stream-p std-rec 'snapshot))
       (should-not (elpaish-recipe-allowed-in-stream-p std-rec 'eaf))
       (should (elpaish-recipe-allowed-in-stream-p eaf-rec 'eaf))
       (should-not (elpaish-recipe-allowed-in-stream-p eaf-rec 'snapshot))
       (elpaish-build-all 'all elpaish-output-dir)
       (should (elpaish-recipe-version-for-stream eaf-rec 'eaf))
       (should-not (elpaish-recipe-version-for-stream eaf-rec 'snapshot))
       (let ((read-archive
              (lambda (stream)
                (with-temp-buffer
                  (insert-file-contents
                   (expand-file-name "archive-contents"
                                     (elpaish-stream-dir stream elpaish-output-dir)))
                  (read (current-buffer))))))
         (let ((snap (cdr (funcall read-archive 'snapshot)))
               (staging (cdr (funcall read-archive 'staging)))
               (eaf (cdr (funcall read-archive 'eaf))))
           (should (assq 'std-pkg snap))
           (should-not (assq 'eaf-pkg snap))
           (should (assq 'std-pkg staging))
           (should-not (assq 'eaf-pkg staging))
           (should (assq 'eaf-pkg eaf))
           (should-not (assq 'std-pkg eaf))))))))

(ert-deftest elpaish-test-collect-recursive-asset-trees ()
  "Test recursive directory collection and asset exclusions in tarballs."
  (elpaish-test-with-temp-env
   (let* ((pkg-dir (expand-file-name "asset-pkg" temp-dir)))
     (elpaish-test-create-dummy-pkg pkg-dir "asset-pkg" "1.0.0" "Asset Tree")
     (make-directory (expand-file-name "core/js" pkg-dir) t)
     (make-directory (expand-file-name "core/__pycache__" pkg-dir) t)
     (make-directory (expand-file-name "core/node_modules/mod" pkg-dir) t)
     (make-directory (expand-file-name "core/.venv/bin" pkg-dir) t)
     (with-temp-file (expand-file-name "eaf.py" pkg-dir) (insert "print('ok')\n"))
     (with-temp-file (expand-file-name "dependencies.json" pkg-dir) (insert "{}\n"))
     (with-temp-file (expand-file-name "core/sub.py" pkg-dir) (insert "x = 1\n"))
     (with-temp-file (expand-file-name "core/test-fixture.json" pkg-dir) (insert "{}\n"))
     (with-temp-file (expand-file-name "core/test-helper.el" pkg-dir) (insert "(provide 'test-helper)\n"))
     (with-temp-file (expand-file-name "core/js/bridge.js" pkg-dir) (insert "console.log(1);\n"))
     (with-temp-file (expand-file-name "core/__pycache__/sub.cpython-312.pyc" pkg-dir) (insert "junk"))
     (with-temp-file (expand-file-name "core/node_modules/mod/index.js" pkg-dir) (insert "junk"))
     (with-temp-file (expand-file-name "core/.venv/bin/python" pkg-dir) (insert "junk"))
     (let* ((rec (elpaish-register-package
                  'asset-pkg pkg-dir
                  :streams '(eaf)
                  :files '("asset-pkg.el" "eaf.py" "core" "dependencies.json")
                  :preflight-skip t))
            (collected (elpaish--collect-files pkg-dir (elpaish-recipe-files rec)
                                               "asset-pkg" rec)))
       (should (member "asset-pkg.el" collected))
       (should (member "eaf.py" collected))
       (should (member "dependencies.json" collected))
       (should (member "core/sub.py" collected))
       (should (member "core/test-fixture.json" collected))
       (should (member "core/js/bridge.js" collected))
       (should-not (member "core/test-helper.el" collected))
       (should-not (member "core/__pycache__/sub.cpython-312.pyc" collected))
       (should-not (member "core/node_modules/mod/index.js" collected))
       (should-not (member "core/.venv/bin/python" collected))
       (let ((tar-file (elpaish-build-package rec 'eaf elpaish-output-dir)))
         (should (string-suffix-p ".tar" tar-file))
         (should (eq (elpaish-recipe-built-type rec) 'tar))
         (with-temp-buffer
           (should (zerop (call-process "tar" nil t nil "-tf" tar-file)))
           (let ((out (buffer-string)))
             (should (string-match-p "core/sub\\.py" out))
             (should (string-match-p "core/js/bridge\\.js" out))
             (should-not (string-match-p "__pycache__" out))
             (should-not (string-match-p "node_modules" out)))))))))

(ert-deftest elpaish-test-collect-recursive-globs ()
  "Test `**' recursive glob patterns in `elpaish--collect-files'."
  (elpaish-test-with-temp-env
   (let ((pkg-dir (expand-file-name "glob-pkg" temp-dir)))
     (elpaish-test-create-dummy-pkg pkg-dir "glob-pkg" "1.0.0" "Glob Test")
     (make-directory (expand-file-name "core/nested" pkg-dir) t)
     (with-temp-file (expand-file-name "core/a.py" pkg-dir) (insert "a\n"))
     (with-temp-file (expand-file-name "core/nested/b.py" pkg-dir) (insert "b\n"))
     (with-temp-file (expand-file-name "core/nested/c.txt" pkg-dir) (insert "c\n"))
     (let ((collected (elpaish--collect-files pkg-dir '("glob-pkg.el" "core/**/*.py") "glob-pkg")))
       (should (member "glob-pkg.el" collected))
       (should (member "core/a.py" collected))
       (should (member "core/nested/b.py" collected))
       (should-not (member "core/nested/c.txt" collected))))))

(ert-deftest elpaish-test-website-and-keyring-eaf ()
  "Test website labels/cards/snippets and keyring resolution for `eaf'."
  (should (equal (elpaish-website--stream-label 'eaf) "eaf"))
  (let ((elpaish-base-url "https://example.com/elpaish/"))
    (should (equal (elpaish-website--stream-url 'eaf) "https://example.com/elpaish/eaf/"))
    (should (string-match-p "elpaish-eaf" (elpaish-website--stream-config-snippet 'eaf)))
    (should (string-match-p "eaf/" (elpaish-website--package-archives-snippet)))
    (should (assoc "eaf/" (elpaish-website--stream-cards))))
  (should (eq (elpaish-keyring--canonical-stream 'eaf) 'eaf))
  (should (eq (elpaish-keyring--canonical-stream 'elpaish-eaf) 'eaf))
  (let ((package-archives nil)
        (package-archive-contents '(t))
        (elpaish-base-url "https://example.com/elpaish/"))
    (elpaish-keyring-setup 'eaf)
    (should (equal (cdr (assoc "eaf" package-archives))
                   "https://example.com/elpaish/eaf/"))))

(ert-deftest elpaish-test-setup-metadata-roundtrip ()
  "Test `:setup' and `:setup-manifest' round-trip in pkg.el and archive-contents."
  (elpaish-test-with-temp-env
   (let* ((pkg-dir (expand-file-name "eaf-demo" temp-dir)))
     (make-directory pkg-dir t)
     (with-temp-file (expand-file-name "eaf-demo.el" pkg-dir)
       (insert ";;; eaf-demo.el --- EAF demo -*- lexical-binding: t; -*-\n(provide 'eaf-demo)\n"))
     (with-temp-file (expand-file-name "dependencies.json" pkg-dir)
       (insert "{\"pacman\": [\"aria2\"]}\n"))
     (elpaish-register-package
      'eaf-demo pkg-dir
      :streams '(eaf)
      :files '("eaf-demo.el" "dependencies.json")
      :requires '(eaf)
      :url "https://example.com/eaf-demo"
      :keywords '("eaf" "tools")
      :setup '(:venv-group "eaf")
      :setup-manifest "dependencies.json"
      :preflight-skip t)
     (elpaish-build-all 'eaf elpaish-output-dir)
     (let* ((eaf-dir (elpaish-stream-dir 'eaf elpaish-output-dir))
            (ac-file (expand-file-name "archive-contents" eaf-dir))
            (ac-data (with-temp-buffer
                       (insert-file-contents ac-file)
                       (read (current-buffer))))
            (entry (assq 'eaf-demo (cdr ac-data)))
            (extras (aref (cdr entry) 4))
            (setup-extra (cdr (assq :elpaish-setup extras)))
            (tar-file (car (directory-files eaf-dir t "\\`eaf-demo-.*\\.tar\\'"))))
       (should (equal (plist-get setup-extra :venv-group) "eaf"))
       (should (equal (plist-get setup-extra :manifest) "dependencies.json"))
       (should tar-file)
       ;; Verify <pkg>-pkg.el inside the tarball parses cleanly via package.el
       (let ((unpack-dir (make-temp-file "elpaish-unpack-" t)))
         (unwind-protect
             (progn
               (should (zerop (call-process "tar" nil nil nil "-xf" tar-file "-C" unpack-dir)))
               (let* ((pkg-el (car (directory-files-recursively unpack-dir "eaf-demo-pkg\\.el\\'")))
                      (desc (with-temp-buffer
                              (insert-file-contents pkg-el)
                              (package-process-define-package (read (current-buffer))))))
                 (should (equal (mapcar #'car (package-desc-reqs desc)) '(eaf)))
                 (should (equal (cdr (assq :keywords (package-desc-extras desc)))
                                '("eaf" "tools")))
                 (should (equal (cdr (assq :elpaish-setup (package-desc-extras desc)))
                                setup-extra))))
           (delete-directory unpack-dir t)))))))

(ert-deftest elpaish-test-packages-file-override-precedence ()
  "Test `elpaish-packages-file' overrides default `elpaish-packages-files'."
  (elpaish-test-with-temp-env
   (let* ((custom-file (expand-file-name "custom-packages.el" temp-dir)))
     (with-temp-file custom-file (insert ";; custom\n"))
     (let ((elpaish-packages-file custom-file)
           (elpaish-packages-files '("packages.el")))
       (should (equal (elpaish-find-packages-files) (list custom-file)))))))

(ert-deftest elpaish-test-preflight-skips-uncloned-remote-siblings ()
  "Preflight does not clone or fail on unrelated remote recipes in registry."
  (elpaish-test-with-temp-env
   (let ((pkg-dir (expand-file-name "local-pkg" temp-dir))
         (cloned nil)
         (elpaish-run-preflight t))
     (elpaish-test-create-dummy-pkg pkg-dir "local-pkg" "1.0.0" "Local Pkg")
     (let ((local-rec (elpaish-register-package 'local-pkg pkg-dir :preflight-skip '(checkdoc))))
       (elpaish-register-package 'eaf "https://example.com/eaf.git" :streams '(eaf))
       (cl-letf (((symbol-function 'elpaish--resolve-repo-path-1)
                  (lambda (r)
                    (when (equal (elpaish-recipe-name r) "eaf")
                      (push "eaf" cloned)
                      (error "git clone eaf failed"))
                    pkg-dir))
                 ((symbol-function 'elpaish-check-package)
                  (lambda (&rest _) (list :passed t :errors nil))))
         (should (elpaish-preflight-package local-rec))
         (should-not cloned))))))

(ert-deftest elpaish-test-resolve-repo-path-cleans-partial-clone-dirs ()
  "Partial non-git directory is cleaned before clone and after clone failure."
  (elpaish-test-with-temp-env
   (let* ((elpaish-work-dir (expand-file-name "repos/" temp-dir))
          (pkg-dir (expand-file-name "broken" elpaish-work-dir))
          (rec (elpaish-register-package 'broken "https://example.com/broken.git")))
     (make-directory pkg-dir t)
     (with-temp-file (expand-file-name "leftover" pkg-dir) (insert "stale"))
     (cl-letf (((symbol-function 'elpaish--git-run)
                (lambda (_dir &rest args)
                  (when (equal (car args) "clone")
                    (should-not (file-exists-p pkg-dir))
                    (make-directory pkg-dir t)
                    (error "git clone failed")))))
       (should-error (elpaish--resolve-repo-path-1 rec))
       (should-not (file-exists-p pkg-dir))))))

(ert-deftest elpaish-test-async-build-package-form-isolates-worker-state ()
  "Worker build form isolates `elpaish-work-dir', caches, and registry."
  (elpaish-test-with-temp-env
   (let* ((repo (expand-file-name "repo" temp-dir))
          (staging-dir (expand-file-name "staging" temp-dir))
          (global-work (expand-file-name "global-repos/" temp-dir))
          (elpaish-work-dir global-work)
          (elpaish-registry (make-hash-table :test 'equal))
          (seen-work-dir nil)
          (seen-default-dir nil))
     (elpaish-test-create-dummy-pkg repo "iso-pkg" "1.0" "Isolated Pkg")
     (let ((rec (elpaish-register-package 'iso-pkg repo :preflight-skip t)))
       (cl-letf (((symbol-function 'elpaish-build-package)
                  (lambda (r _stream out-dir)
                    (setq seen-work-dir elpaish-work-dir
                          seen-default-dir default-directory)
                    (make-directory out-dir t)
                    (let ((art (expand-file-name (format "%s-1.0.el" (elpaish-recipe-name r)) out-dir)))
                      (with-temp-file art (insert ";; ok\n"))
                      art))))
         (let ((elpaish-registry (make-hash-table :test 'equal)))
           (let ((res (eval (elpaish-async--build-package-form
                             'iso-pkg 'snapshot staging-dir nil nil (list rec))
                            t)))
             (should (eq (plist-get res :status) :ok))
             (should (equal seen-work-dir (expand-file-name "repos/" staging-dir)))
             (should (equal seen-default-dir (file-name-as-directory (expand-file-name staging-dir))))
             (should (equal elpaish-work-dir global-work))
             (should (zerop (hash-table-count elpaish-registry))))))))))

(ert-deftest elpaish-test-build-waves-ordering-and-cycles ()
  "Test `:build-depends' wave partitioning, absent deps, and cycle detection."
  (elpaish-test-with-temp-env
   (let* ((app (elpaish-register-package 'denote-web "/tmp/denote-web"
                                         :build-depends '(webx missing-pkg)))
          (lib (elpaish-register-package 'webx "/tmp/webx"))
          (other (elpaish-register-package 'alpha "/tmp/alpha")))
     (should (equal (elpaish-recipe-build-depends app) '("webx" "missing-pkg")))
     (let ((waves (elpaish--build-waves (list other app lib))))
       (should (= (length waves) 2))
       (should (equal (mapcar #'elpaish-recipe-name (nth 0 waves)) '("alpha" "webx")))
       (should (equal (mapcar #'elpaish-recipe-name (nth 1 waves)) '("denote-web")))))
   (let ((elpaish-registry (make-hash-table :test 'equal)))
     (let ((a (elpaish-register-package 'a "/tmp/a" :build-depends '(b)))
           (b (elpaish-register-package 'b "/tmp/b" :build-depends '(a))))
       (should-error (elpaish--build-waves (list a b)))))))

(ert-deftest elpaish-test-build-all-respects-build-depends ()
  "Test `elpaish-build-all' runs dependencies first and skips dependents on failure."
  (elpaish-test-with-temp-env
   (let ((dep-dir (expand-file-name "webx" temp-dir))
         (app-dir (expand-file-name "denote-web" temp-dir))
         (order nil)
         (elpaish-parallel-jobs 1))
     (elpaish-test-create-dummy-pkg dep-dir "webx" "1.0.0" "Webx")
     (elpaish-test-create-dummy-pkg app-dir "denote-web" "1.0.0" "Denote Web")
     (elpaish-register-package 'denote-web app-dir :build-depends '(webx))
     (elpaish-register-package 'webx dep-dir)
     (cl-letf (((symbol-function 'elpaish-build-package)
                (lambda (recipe &rest _)
                  (push (elpaish-recipe-name recipe) order)
                  nil)))
       (elpaish--build-all-sync 'snapshot elpaish-output-dir)
       (should (equal (nreverse order) '("webx" "denote-web")))))
   (let ((dep-dir (expand-file-name "webx-fail" temp-dir))
         (app-dir (expand-file-name "denote-fail" temp-dir))
         (ran nil)
         (elpaish-registry (make-hash-table :test 'equal))
         (elpaish-parallel-jobs 1))
     (elpaish-test-create-dummy-pkg dep-dir "webx" "1.0.0" "Webx")
     (elpaish-test-create-dummy-pkg app-dir "denote-web" "1.0.0" "Denote Web")
     (elpaish-register-package 'denote-web app-dir :build-depends '(webx))
     (elpaish-register-package 'webx dep-dir)
     (cl-letf (((symbol-function 'elpaish-build-package)
                (lambda (recipe &rest _)
                  (push (elpaish-recipe-name recipe) ran)
                  (when (equal (elpaish-recipe-name recipe) "webx")
                    (error "boom")))))
       (let ((err (should-error (elpaish--build-all-sync 'snapshot elpaish-output-dir))))
         (should (equal ran '("webx")))
         (should (string-match-p "Build dependency failed: webx" (error-message-string err))))))))

(ert-deftest elpaish-test-run-build-command-callable-in-process ()
  "Test `:build-command' runs callables in-process with repo dir bound."
  (elpaish-test-with-temp-env
   (let* ((app-dir (expand-file-name "orgx-web" temp-dir))
          (seen nil)
          (recipe (elpaish-register-package
                   'orgx-web app-dir
                   :build-command (lambda (dir)
                                    (setq seen (list dir (expand-file-name default-directory)))))))
     (make-directory app-dir t)
     (cl-letf (((symbol-function 'call-process)
                (lambda (&rest _) (error "Unexpected subprocess"))))
       (elpaish--run-build-command recipe app-dir)
       (should (equal seen
                      (list (expand-file-name app-dir)
                            (file-name-as-directory (expand-file-name app-dir)))))))))

(ert-deftest elpaish-test-build-webx-frontend-uses-sibling ()
  "Test `elpaish-build-webx-frontend' loads sibling `webx-build.el' in-process."
  (elpaish-test-with-temp-env
   (let* ((webx-dir (expand-file-name "webx.el" temp-dir))
          (app-dir (expand-file-name "orgx-web" temp-dir))
          (load-path (copy-sequence load-path))
          (called-with nil))
     (make-directory webx-dir t)
     (make-directory app-dir t)
     (with-temp-file (expand-file-name "webx-build.el" webx-dir)
       (insert "(defvar webx-build--directory (file-name-directory (or load-file-name buffer-file-name)))\n"
               "(defvar elpaish-test-webx-build-called nil)\n"
               "(defun webx-build-frontend (&optional dir) (setq elpaish-test-webx-build-called dir))\n"
               "(provide 'webx-build)\n"))
     (unwind-protect
         (cl-letf (((symbol-function 'call-process)
                    (lambda (&rest _) (error "Unexpected subprocess"))))
           (setq called-with (elpaish-build-webx-frontend app-dir))
           (should (equal called-with (expand-file-name app-dir))))
       (when (featurep 'webx-build)
         (setq features (delq 'webx-build features)))))))

(defconst elpaish-test--packages-file
  (expand-file-name "../packages.el"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "Path to the repository's `packages.el' manifest.")

(ert-deftest elpaish-test-packages-orgx-web-uses-packaged-build-fn ()
  "Verify `webx', `orgx-web', and `denote-web' use pure-Elisp frontend builds."
  (elpaish-test-with-temp-env
   (load elpaish-test--packages-file nil t)
   (dolist (pkg '("webx" "orgx-web" "denote-web"))
     (let ((recipe (map-elt elpaish-registry pkg)))
       (should recipe)
       (should (eq (elpaish-recipe-build-command recipe)
                   #'elpaish-build-webx-frontend))
       (should (null (elpaish-recipe-build-requires recipe)))
       (should (member "assets/dist/**" (elpaish-recipe-files recipe)))
       (should-not (member "assets/dist/*.mjs" (elpaish-recipe-files recipe)))
       (should-not (member "package.json" (elpaish-recipe-files recipe)))
       (should-not (member "bun.lock" (elpaish-recipe-files recipe)))
       (should-not (member "scripts/bundle-dist.mjs" (elpaish-recipe-files recipe)))))
   (let ((webx-recipe (map-elt elpaish-registry "webx")))
     (should (member "testing/**" (elpaish-recipe-files webx-recipe))))))

(ert-deftest elpaish-test-expand-file-pattern-includes-runtime-assets ()
  "Verify `assets/dist/**' collects nested runtime modules and license files."
  (let* ((tmp (make-temp-file "elpaish-assets-" t))
         (dist (expand-file-name "assets/dist" tmp))
         (rt (expand-file-name "runtime" dist)))
    (unwind-protect
        (let ((default-directory (file-name-as-directory tmp)))
          (make-directory rt t)
          (dolist (rel '("assets/dist/dom.mjs"
                         "assets/dist/dom.mjs.map"
                         "assets/dist/runtime/prelude.mjs"
                         "assets/dist/runtime/prelude.mjs.map"
                         "assets/dist/runtime/COPYING.RUNTIME"))
            (with-temp-file (expand-file-name rel tmp)
              (insert "ok\n")))
          (let ((matched (sort (elpaish--expand-file-pattern tmp "assets/dist/**")
                               #'string<)))
            (should (equal matched
                           '("assets/dist/dom.mjs"
                             "assets/dist/dom.mjs.map"
                             "assets/dist/runtime/COPYING.RUNTIME"
                             "assets/dist/runtime/prelude.mjs"
                             "assets/dist/runtime/prelude.mjs.map")))))
      (delete-directory tmp t))))

(provide 'test-elpaish)
;;; test-elpaish.el ends here
