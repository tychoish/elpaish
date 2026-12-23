;;; test-elpaish-ops.el --- Tests for elpaish-ops -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:

;; Status, rebuild, upgrade, workflow and snippet operations and the MCP
;; tools over them.  Git fixtures are throwaway repositories in /tmp.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'elpaish)
(require 'elpaish-ops)

(defun elpaish-ops-test--git (dir &rest args)
  "Run git ARGS in DIR and return trimmed output, signaling on failure."
  (let ((default-directory (file-name-as-directory dir)))
    (with-temp-buffer
      (unless (zerop (apply #'call-process "git" nil t nil
                            "-c" "user.name=t" "-c" "user.email=t@example.org"
                            "-c" "commit.gpgsign=false" args))
        (error "git %s failed: %s" args (buffer-string)))
      (string-trim (buffer-string)))))

(defun elpaish-ops-test--commit (dir &optional message)
  "Create an empty commit in DIR with MESSAGE; return its hash."
  (elpaish-ops-test--git dir "commit" "--allow-empty" "-q" "-m" (or message "c"))
  (elpaish-ops-test--git dir "rev-parse" "HEAD"))

(defun elpaish-ops-test--repo (parent name)
  "Create git repository NAME (branch main, one commit) under PARENT."
  (let ((dir (expand-file-name name parent)))
    (make-directory dir t)
    (elpaish-ops-test--git dir "init" "-q" "-b" "main")
    (elpaish-ops-test--commit dir "init")
    dir))

(defmacro elpaish-ops-test--with-registry (var &rest body)
  "Run BODY with an empty registry and VAR bound to a temporary directory."
  (declare (indent 1))
  `(let* ((,var (file-name-as-directory (make-temp-file "elpaish-ops-" t)))
          (elpaish-registry (make-hash-table :test 'equal))
          (elpaish--resolved-repo-path-cache (make-hash-table :test 'eq))
          (elpaish-work-dir (expand-file-name "work/" ,var)))
     (unwind-protect (progn ,@body)
       (delete-directory ,var t))))

(defun elpaish-ops-test--register (name repo &optional built-hash)
  "Register NAME at REPO with BUILT-HASH and return its recipe."
  (elpaish-register-package name repo :branch "main")
  (let ((recipe (gethash (symbol-name name) elpaish-registry)))
    (setf (elpaish-recipe-built-hash recipe) built-hash)
    recipe))

(defun elpaish-ops-test--package (result name)
  "Return NAME's record in status RESULT."
  (seq-find (lambda (p) (equal (plist-get p :package) name))
            (append (plist-get result :packages) nil)))

;;;; HEAD without spawning git

(ert-deftest elpaish-ops-test-head-hash-matches-git ()
  "The file-based HEAD lookup agrees with git for branches, detached HEADs,
packed refs and linked worktrees."
  (elpaish-ops-test--with-registry tmp
    (let* ((repo (elpaish-ops-test--repo tmp "repo")))
      (should (equal (elpaish-ops--head-hash repo)
                     (elpaish-ops-test--git repo "rev-parse" "HEAD")))
      (elpaish-ops-test--commit repo)
      (elpaish-ops-test--git repo "pack-refs" "--all")
      (should (equal (elpaish-ops--head-hash repo)
                     (elpaish-ops-test--git repo "rev-parse" "HEAD")))
      (let ((wt (expand-file-name "wt" tmp)))
        (elpaish-ops-test--git repo "worktree" "add" "-q" "-b" "topic" wt)
        (elpaish-ops-test--commit wt)
        (should (equal (elpaish-ops--head-hash wt)
                       (elpaish-ops-test--git wt "rev-parse" "HEAD")))
        (should-not (equal (elpaish-ops--head-hash wt) (elpaish-ops--head-hash repo))))
      (elpaish-ops-test--git repo "checkout" "-q" "--detach" "HEAD~1")
      (should (equal (elpaish-ops--head-hash repo)
                     (elpaish-ops-test--git repo "rev-parse" "HEAD"))))))

(ert-deftest elpaish-ops-test-head-hash-nil-outside-a-repository ()
  "A directory without git metadata yields nil, not an error."
  (elpaish-ops-test--with-registry tmp
    (should-not (elpaish-ops--head-hash tmp))))

(ert-deftest elpaish-ops-test-git-parallel-collects-all-results ()
  "Concurrent git jobs return each key's output, nil for failures."
  (elpaish-ops-test--with-registry tmp
    (let* ((repo (elpaish-ops-test--repo tmp "repo"))
           (elpaish-parallel-jobs 2)
           (jobs (append (mapcar (lambda (i) (list i repo "rev-list" "--count" "HEAD"))
                                 (number-sequence 1 5))
                         (list (list 'bad repo "rev-list" "--count" "nosuchref..HEAD"))))
           (results (elpaish-ops--git-parallel jobs)))
      (should (= (length results) 6))
      (dolist (i (number-sequence 1 5))
        (should (equal (alist-get i results) "1")))
      (should (null (alist-get 'bad results))))))

(ert-deftest elpaish-ops-test-git-parallel-async-returns-immediately ()
  "Async git runner returns before completion and collects all results."
  (elpaish-ops-test--with-registry tmp
    (let* ((repo (elpaish-ops-test--repo tmp "repo"))
           (elpaish-parallel-jobs 2)
           (jobs (append (mapcar (lambda (i) (list i repo "rev-list" "--count" "HEAD"))
                                 (number-sequence 1 4))
                         (list (list 'bad repo "rev-list" "--count" "nosuchref..HEAD"))))
           (done nil)
           (results nil)
           (deadline (+ (float-time) 10)))
      (elpaish-ops--git-parallel-async
       jobs (lambda (res) (setq results res done t)))
      (should-not done)
      (while (and (not done) (< (float-time) deadline))
        (accept-process-output nil 0.01))
      (should done)
      (should (= (length results) 5))
      (dolist (i (number-sequence 1 4))
        (should (equal (alist-get i results) "1")))
      (should (null (alist-get 'bad results))))))

;;;; Status

(ert-deftest elpaish-ops-test-status-reports-deltas ()
  "Status reports New, a commit count and Uncloned, and never clones."
  (elpaish-ops-test--with-registry tmp
    (let* ((fresh (elpaish-ops-test--repo tmp "fresh"))
           (behind (elpaish-ops-test--repo tmp "behind"))
           (built (elpaish-ops-test--git behind "rev-parse" "HEAD"))
           (current (elpaish-ops-test--repo tmp "current")))
      (elpaish-ops-test--commit behind)
      (elpaish-ops-test--commit behind)
      (elpaish-ops-test--register 'fresh fresh)
      (elpaish-ops-test--register 'behind behind built)
      (elpaish-ops-test--register 'current current
                                  (elpaish-ops-test--git current "rev-parse" "HEAD"))
      (elpaish-register-package 'remote "https://example.invalid/remote.git" :branch "main")
      (cl-letf (((symbol-function 'elpaish--resolve-repo-path)
                 (lambda (&rest _) (error "status must not resolve (clone or fetch) repos"))))
        (let ((res (elpaish-ops-status)))
          (should (= (plist-get res :total_packages) 4))
          (should (= (plist-get res :behind_count) 2))
          (should (equal (mapcar (lambda (p) (plist-get p :package))
                                 (append (plist-get res :packages) nil))
                         '("behind" "current" "fresh" "remote")))
          (let ((p (elpaish-ops-test--package res "behind")))
            (should (equal (plist-get p :delta) "+2"))
            (should (eq (plist-get p :behind) t))
            (should (equal (plist-get p :current_hash)
                           (substring (elpaish-ops-test--git behind "rev-parse" "HEAD") 0 7))))
          (should (equal (plist-get (elpaish-ops-test--package res "current") :delta) "+0"))
          (should (eq (plist-get (elpaish-ops-test--package res "current") :behind) :json-false))
          (should (equal (plist-get (elpaish-ops-test--package res "fresh") :delta) "+New"))
          (let ((p (elpaish-ops-test--package res "remote")))
            (should (equal (plist-get p :delta) "+Uncloned"))
            (should (eq (plist-get p :exists) :json-false))
            (should (equal (plist-get p :current_hash) "N/A")))))
      (should-not (file-exists-p elpaish-work-dir)))))

(ert-deftest elpaish-ops-test-status-filters ()
  "PACKAGES and BEHIND-ONLY narrow the rows but not the totals' meaning."
  (elpaish-ops-test--with-registry tmp
    (let* ((a (elpaish-ops-test--repo tmp "a"))
           (b (elpaish-ops-test--repo tmp "b")))
      (elpaish-ops-test--register 'a a (elpaish-ops-test--git a "rev-parse" "HEAD"))
      (elpaish-ops-test--register 'b b)
      (let ((res (elpaish-ops-status :behind-only t)))
        (should (= (plist-get res :total_packages) 2))
        (should (equal (mapcar (lambda (p) (plist-get p :package))
                               (append (plist-get res :packages) nil))
                       '("b"))))
      (let ((res (elpaish-ops-status :packages '(a))))
        (should (= (plist-get res :total_packages) 1))
        (should (= (length (plist-get res :packages)) 1))))))

(ert-deftest elpaish-ops-test-status-scopes-to-source-directory ()
  "A recipe with a source directory counts only commits touching it."
  (elpaish-ops-test--with-registry tmp
    (let* ((repo (elpaish-ops-test--repo tmp "mono"))
           (sub (expand-file-name "pkg/" repo)))
      (make-directory sub t)
      (with-temp-file (expand-file-name "a.el" sub) (insert "1"))
      (elpaish-ops-test--git repo "add" ".")
      (elpaish-ops-test--git repo "commit" "-q" "-m" "touch pkg")
      (let ((built (elpaish-ops-test--git repo "rev-parse" "HEAD")))
        (elpaish-ops-test--commit repo "elsewhere")
        (elpaish-register-package 'mono repo :branch "main" :source-dir "pkg")
        (setf (elpaish-recipe-built-hash (gethash "mono" elpaish-registry)) built)
        (let ((p (elpaish-ops-test--package (elpaish-ops-status) "mono")))
          (should (equal (plist-get p :delta) "+0"))
          (should (eq (plist-get p :behind) :json-false)))))))

(ert-deftest elpaish-ops-test-dashboard-shares-status-entries ()
  "The interactive status table is built from the same entries."
  (elpaish-ops-test--with-registry tmp
    (let* ((repo (elpaish-ops-test--repo tmp "repo"))
           (built (elpaish-ops-test--git repo "rev-parse" "HEAD")))
      (elpaish-ops-test--commit repo)
      (elpaish-ops-test--register 'repo repo built)
      (with-temp-buffer
        (elpaish-status-mode)
        (elpaish-status-refresh)
        (let ((row (cadr (assoc "repo" tabulated-list-entries))))
          (should (equal (aref row 6) "+1"))
          (should (equal (aref row 5)
                         (substring (elpaish-ops-test--git repo "rev-parse" "HEAD") 0 7))))))))

;;;; Rebuild

(ert-deftest elpaish-ops-test-rebuild-dispatch ()
  "Single, behind-only and full rebuilds call the matching builders."
  (elpaish-ops-test--with-registry tmp
    (let* ((a (elpaish-ops-test--repo tmp "a"))
           (b (elpaish-ops-test--repo tmp "b"))
           calls)
      (elpaish-ops-test--register 'a a (elpaish-ops-test--git a "rev-parse" "HEAD"))
      (elpaish-ops-test--register 'b b)
      (cl-letf (((symbol-function 'elpaish-build-single)
                 (lambda (recipe stream) (push (list 'single (elpaish-recipe-name recipe) stream) calls)))
                ((symbol-function 'elpaish-build-package)
                 (lambda (recipe stream &rest _) (push (list 'package (elpaish-recipe-name recipe) stream) calls)))
                ((symbol-function 'elpaish-build-all)
                 (lambda (stream) (push (list 'all stream) calls)))
                ((symbol-function 'elpaish-generate-archive-contents)
                 (lambda (stream &rest _) (push (list 'contents stream) calls)))
                ((symbol-function 'elpaish-generate-stream-index)
                 (lambda (stream &rest _) (push (list 'index stream) calls))))
        (let ((res (elpaish-ops-rebuild :package "a" :stream 'stable)))
          (should (equal (plist-get res :status) "ok"))
          (should (equal (plist-get res :rebuilt) ["a"]))
          (should (equal (nreverse calls) '((single "a" stable)))))
        (setq calls nil)
        (let ((res (elpaish-ops-rebuild :behind-only t)))
          (should (equal (plist-get res :rebuilt) ["b"]))
          (should (equal (nreverse calls)
                         '((package "b" snapshot) (contents snapshot) (index snapshot)))))
        (setq calls nil)
        (let ((res (elpaish-ops-rebuild)))
          (should (= (plist-get res :count) 2))
          (should (equal (nreverse calls) '((all snapshot)))))
        (setq calls nil)
        (let ((res (elpaish-ops-rebuild :behind-only t :package "all")))
          (should (equal (plist-get res :rebuilt) ["b"])))
        (should-error (elpaish-ops-rebuild :package "missing") :type 'user-error)))))

(ert-deftest elpaish-ops-test-rebuild-collects-errors ()
  "A failing package is reported without losing the others."
  (elpaish-ops-test--with-registry tmp
    (let ((a (elpaish-ops-test--repo tmp "a"))
          (b (elpaish-ops-test--repo tmp "b")))
      (elpaish-ops-test--register 'a a)
      (elpaish-ops-test--register 'b b)
      (cl-letf (((symbol-function 'elpaish-build-package)
                 (lambda (recipe &rest _)
                   (when (equal (elpaish-recipe-name recipe) "a") (error "boom"))))
                ((symbol-function 'elpaish-generate-archive-contents) #'ignore)
                ((symbol-function 'elpaish-generate-stream-index) #'ignore))
        (let ((res (elpaish-ops-rebuild :behind-only t)))
          (should (equal (plist-get res :status) "partial_error"))
          (should (equal (plist-get res :rebuilt) ["b"]))
          (should (equal (plist-get (aref (plist-get res :errors) 0) :error) "boom"))))
      (cl-letf (((symbol-function 'elpaish-build-all) (lambda (&rest _) (error "no gpg"))))
        (let ((res (elpaish-ops-rebuild)))
          (should (equal (plist-get res :status) "error"))
          (should (= (plist-get res :count) 0)))))))

;;;; Workflows and snippets

(ert-deftest elpaish-ops-test-workflow-prefers-magit-dash ()
  "Workflow dispatch uses magit-dash when it is available."
  (let (called)
    (cl-letf (((symbol-function 'elpaish-ops--magit-dash-workflow-p) (lambda () t))
              ((symbol-function 'magit-dash-gh-workflow-run)
               (lambda (&rest a) (setq called a))))
      (let ((res (elpaish-ops-workflow-run nil nil "dev")))
        (should (equal (plist-get res :method) "magit-dash"))
        (should (equal (car called) elpaish-ops-workflow))
        (should (equal (nth 1 called) elpaish-github-repo-slug))
        (should (equal (nth 2 called) "dev"))))))

(ert-deftest elpaish-ops-test-workflow-falls-back-to-gh ()
  "Without magit-dash the gh CLI runs; failures carry its output."
  (let (cmd result)
    (cl-letf (((symbol-function 'elpaish-ops--magit-dash-workflow-p) (lambda () nil))
              ((symbol-function 'elpaish-ops--gh)
               (lambda (&rest args) (setq cmd args) result)))
      (setq result '(1 . "no such workflow"))
      (let ((res (elpaish-ops-workflow-run "x.yml" "o/r" "main")))
        (should (equal (plist-get res :status) "error"))
        (should (equal (plist-get res :error) "no such workflow"))
        (should (equal cmd '("workflow" "run" "x.yml" "--ref" "main" "-R" "o/r"))))
      (setq result '(0 . ""))
      (should (equal (plist-get (elpaish-ops-workflow-run) :method) "gh-cli"))
      (setq result nil)
      (should (string-match-p "Neither" (plist-get (elpaish-ops-workflow-run) :error))))))

(ert-deftest elpaish-ops-test-recipe-snippet ()
  "The snippet is a readable registration form with the right defaults."
  (let* ((elpaish-github-repo-slug "someone/elpaish")
         (text (elpaish-ops-recipe-snippet 'demo :summary "A demo" :requires '(dash)
                                           :keywords '("tools")))
         (form (read text)))
    (should (eq (car form) 'elpaish-register-package))
    (should (string-match-p "https://github.com/someone/demo.git" text))
    (should (equal (plist-get (nthcdr 3 form) :requires) '(quote (dash))))
    (should (string-match-p ":summary \"A demo\"" text))
    (should (string-match-p "https://elsewhere.example/demo"
                            (elpaish-ops-recipe-snippet "demo" :url "https://elsewhere.example/demo")))
    (should (string-match-p "github.com/me/demo"
                            (elpaish-ops-recipe-snippet "demo" :owner "me")))))

(ert-deftest elpaish-ops-test-resolve-repo-path-fetches-late-tags ()
  "A tag pushed after the initial clone is visible after re-resolving."
  (let* ((tmp (make-temp-file "elpaish-tags-" t))
         (origin (elpaish-ops-test--repo tmp "origin"))
         (elpaish-work-dir (expand-file-name "work" tmp))
         (recipe (elpaish-recipe-create :name "demo"
                                        :repository-path origin
                                        :branch "main")))
    (unwind-protect
        (cl-letf (((symbol-function 'elpaish--remote-url-p) (lambda (_) t))
                  ((symbol-function 'elpaish-recipe-repository-path)
                   (lambda (_) origin)))
          (let* ((elpaish--resolved-repo-path-cache (make-hash-table :test 'eq))
                 (dir (elpaish--resolve-repo-path recipe)))
            (elpaish-ops-test--git origin "tag" "v0.2.0")
            (setq elpaish--resolved-repo-path-cache (make-hash-table :test 'eq))
            (elpaish--resolve-repo-path recipe)
            (should (equal "v0.2.0" (elpaish-ops-test--git dir "tag" "-l")))))
      (delete-directory tmp t))))

(ert-deftest elpaish-ops-test-eaf-stream-status-and-rebuild ()
  "`elpaish-ops-status' reports `:stream_versions' and `elpaish-ops-rebuild' supports `eaf'."
  (let* ((tmp (make-temp-file "elpaish-ops-eaf-" t))
         (eaf-repo (elpaish-ops-test--repo tmp "eafpkg"))
         (std-repo (elpaish-ops-test--repo tmp "stdpkg"))
         (elpaish-registry (make-hash-table :test #'equal))
         (elpaish-output-dir (expand-file-name "public/" tmp))
         (elpaish-sign-packages nil)
         (elpaish-run-preflight nil))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "eafpkg.el" eaf-repo)
            (insert ";;; eafpkg.el --- EAF pkg -*- lexical-binding: t; -*-\n(provide 'eafpkg)\n"))
          (with-temp-file (expand-file-name "stdpkg.el" std-repo)
            (insert ";;; stdpkg.el --- Std pkg -*- lexical-binding: t; -*-\n(provide 'stdpkg)\n"))
          (elpaish-register-package 'eafpkg eaf-repo :branch "main" :streams '(eaf) :preflight-skip t)
          (elpaish-register-package 'stdpkg std-repo :branch "main" :preflight-skip t)
          (let ((res (elpaish-ops-rebuild :stream 'eaf)))
            (should (equal (plist-get res :status) "ok"))
            (should (equal (plist-get res :stream) "eaf"))
            (should (equal (plist-get res :rebuilt) ["eafpkg"])))
          (let* ((status (elpaish-ops-status))
                 (pkgs (append (plist-get status :packages) nil))
                 (eaf-rec (seq-find (lambda (p) (equal (plist-get p :package) "eafpkg")) pkgs)))
            (should eaf-rec)
            (should-not (equal (plist-get (plist-get eaf-rec :stream_versions) :eaf) "—"))))
      (delete-directory tmp t))))


(ert-deftest elpaish-ops-test-git-parallel-timeout-results ()
  (let ((elpaish-parallel-jobs 1)
        (timeout nil)
        (processes nil)
        (buffers nil)
        (sentinels nil)
        (completion nil))
    (cl-letf (((symbol-function 'run-at-time)
               (lambda (_seconds _repeat callback) (setq timeout callback) nil))
              ((symbol-function 'make-process)
               (lambda (&rest args)
                 (let ((proc (make-symbol "git-process")))
                   (push proc processes)
                   (push (plist-get args :buffer) buffers)
                   (push (plist-get args :sentinel) sentinels)
                   proc)))
              ((symbol-function 'process-status) (lambda (_) 'exit))
              ((symbol-function 'process-exit-status) (lambda (_) 0))
              ((symbol-function 'process-live-p) (lambda (_) t))
              ((symbol-function 'delete-process)
               (lambda (proc) (setq processes (delq proc processes)))))
      (unwind-protect
          (progn
            (elpaish-ops--git-parallel-async
             '((first "/tmp" "a") (running "/tmp" "b") (queued "/tmp" "c"))
             (lambda (results) (push results completion)))
            (with-current-buffer (car buffers) (insert "answer\n"))
            (let ((finished (car processes)))
              (funcall (car sentinels) finished "finished")
              (setq processes (delq finished processes)))
            (funcall timeout)
            (funcall timeout)
            (should-not processes)
            (should-not (seq-some #'buffer-live-p buffers))
            (should (= 1 (length completion)))
            (should (equal '((first . "answer") (queued) (running))
                           (sort (car completion)
                                 (lambda (a b)
                                   (string< (symbol-name (car a))
                                            (symbol-name (car b))))))))
        (mapc #'kill-buffer (seq-filter #'buffer-live-p buffers))))))

(ert-deftest elpaish-ops-test-git-parallel-final-launch-failure ()
  (dolist (jobs '(nil ((failed "/tmp" "failed"))
                     ((ok "/tmp" "ok") (failed "/tmp" "failed"))))
    (let ((elpaish-parallel-jobs 1) completion sentinel buffer)
      (cl-letf (((symbol-function 'run-at-time) (lambda (&rest _) nil))
                ((symbol-function 'make-process)
                 (lambda (&rest args)
                   (if (equal (plist-get args :command) '("git" "failed"))
                       (error "launch failed")
                     (setq sentinel (plist-get args :sentinel))
                     (setq buffer (plist-get args :buffer))
                     'fake-process)))
                ((symbol-function 'process-status) (lambda (_) 'exit))
                ((symbol-function 'process-exit-status) (lambda (_) 0)))
        (unwind-protect
            (progn
              (elpaish-ops--git-parallel-async
               jobs (lambda (results) (push results completion)))
              (when sentinel (funcall sentinel 'fake-process "finished"))
              (should (= 1 (length completion)))
              (should (= (length jobs) (length (car completion))))
              (when jobs
                (should (equal '(failed) (assq 'failed (car completion))))))
          (when (buffer-live-p buffer) (kill-buffer buffer)))))))


(provide 'test-elpaish-ops)
;;; test-elpaish-ops.el ends here
