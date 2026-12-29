;;; packages.el --- Package definitions for ELPAish archive -*- lexical-binding: t; -*-

;; Pure package recipe definitions for the ELPAish repository.
;; Loaded at build time by elpaish build runners or via (elpaish-load-packages).

(require 'elpaish)
(require 'elpaish-recipes)

(elpaish-register-package
 'degen
 (elpaish-recipe-path "degen.el" "https://github.com/tychoish/degen.el.git")
 :branch "main"
 :test-dir "test"
 :disabled t
 :summary "Configuration and bootstrapping"
 :url "https://github.com/tychoish/degen.el"
 :keywords '("convenience" "initialization"))

(elpaish-register-package
 'cmdr
 (elpaish-recipe-path "cmdr.el" "https://github.com/tychoish/cmdr.el.git")
 :branch "main"
 :test-dir "test"
 :summary "Command registry with Transient and annotated completion frontends"
 :url "https://github.com/tychoish/cmdr.el"
 :keywords '("convenience" "tools"))

(elpaish-register-package
 'annotated-completing-read
 (elpaish-recipe-path "https://github.com/tychoish/annotated-completing-read.git")
 :branch "main"
 :test-dir "test"
 :summary "Annotated completing-read interface with aligned annotations"
 :url "https://github.com/tychoish/annotated-completing-read"
 :keywords '("convenience" "completion" "matching"))

(elpaish-register-package
 'dashux
 (elpaish-recipe-path "https://github.com/tychoish/dashux.el.git")
 :branch "main"
 :test-dir "test"
 :summary "Composable dashboard filters and persistent views"
 :url "https://github.com/tychoish/dashux.el"
 :keywords '("convenience" "tools"))

(elpaish-register-package
 'hitl
 (elpaish-recipe-path "https://github.com/tychoish/hitl.git")
 :branch "main"
 :test-dir "test"
 :summary "Universal Human-in-the-Loop interaction engine for Emacs"
 :url "https://github.com/tychoish/hitl"
 :keywords '("tools" "convenience"))

(elpaish-register-package
 'agent-shell-workflow
 (elpaish-recipe-path "https://github.com/tychoish/agent-shell-workflow.git")
 :branch "main"
 :test-dir "test"
 :summary "Dynamic workflow composition and template library for agent-shell"
 :url "https://github.com/tychoish/agent-shell-workflow"
 :keywords '("tools" "agent-shell"))

(elpaish-register-package
 'agent-shell-queue
 (elpaish-recipe-path "https://github.com/tychoish/agent-shell-queue.git")
 :branch "main"
 :test-dir "test"
 :summary "Emacs queue manager for AI agent tasks"
 :url "https://github.com/tychoish/agent-shell-queue"
 :keywords '("tools" "agent-shell"))

(elpaish-register-package
 'agent-shell-notifications
 (elpaish-recipe-path "https://github.com/tychoish/agent-shell-notifications.git")
 :fork t
 :preflight-skip t ;; it's a fork -- yolo
 :branch "main"
 :summary "Alert/libnotify notifications for agent-shell"
 :url "https://github.com/tychoish/agent-shell-notifications"
 :keywords '("tools" "agent-shell"))

(elpaish-register-package
 'ollama
 (elpaish-recipe-path "https://github.com/tychoish/ollama.el.git")
 :fork t
 :preflight-skip t ;; it's a fork -- yolo
 :branch "patch-1"
 :files '("ollama.el"
	  "ollama-api.el"
	  "ollama-status.el"
	  "ollama-transient.el"
	  "ollama-utils.el")
 :summary "Manage Ollama models from Emacs"
 :url "https://github.com/tychoish/ollama.el"
 :keywords '("tools" "ai" "ollama"))

(elpaish-register-package
 'magit-dash
 (elpaish-recipe-path "https://github.com/tychoish/magit-dash.git")
 :branch "main"
 :test-dir "test"
 :summary "Status and management dashboard for Magit repositories and worktrees"
 :url "https://github.com/tychoish/magit-dash"
 :keywords '("tools" "vc" "git"))

(elpaish-register-package
 'code-review
 (elpaish-recipe-path "https://github.com/tychoish/code-review.git")
 :fork t
 :preflight-skip t ;; it's a fork -- yolo
 :branch "main"
 :test-dir "test"
 :summary "Review GitHub, GitLab, and Bitbucket PRs in Emacs with local worktrees and gh auth"
 :url "https://github.com/tychoish/code-review"
 :keywords '("tools" "vc" "git"))

(elpaish-register-package
 'diff-review
 (elpaish-recipe-path "https://github.com/tychoish/diff-review.git")
 :fork t
 :hidden t
 :preflight-skip t ;; it's a fork -- yolo
 :branch "main"
 :test-dir "test"
 :summary "Review git diffs with inline changes, file tree sidebar, and viewed marks"
 :url "https://github.com/tychoish/diff-review"
 :keywords '("vc" "git" "tools"))

(elpaish-register-package
 'sprite
 (elpaish-recipe-path "https://github.com/tychoish/sprite.git")
 :branch "main"
 :test-dir "test"
 :requires '(logx)
 :summary "System process management, telemetry, and supervision interface"
 :url "https://github.com/tychoish/sprite"
 :keywords '("processes" "tools"))

(elpaish-register-package
 'orgx
 (elpaish-recipe-path "https://github.com/tychoish/orgx.git")
 :branch "main"
 :test-dir "test"
 :summary "Org mode extensions, structured capture templates, and capture shell"
 :url "https://github.com/tychoish/orgx"
 :keywords '("org" "capture" "tools"))

(elpaish-register-package
 'sprite-mcp
 (elpaish-recipe-path "https://github.com/tychoish/sprite-mcp.git")
 :branch "main"
 :test-dir "test"
 :summary "Spawns sprite daemons hosting mcpkit MCP services"
 :url "https://github.com/tychoish/sprite-mcp"
 :keywords '("tools" "mcp" "daemon" "processes"))

(elpaish-register-package
 'xtdlib
 (elpaish-recipe-path "https://github.com/tychoish/xtdlib.el.git")
 :branch "main"
 :test-dir "test"
 :preflight-skip '(package-lint)
 :summary "Comprehensive standard library extension for Emacs Lisp"
 :url "https://github.com/tychoish/xtdlib.el"
 :keywords '("extensions" "lisp"))

(elpaish-register-package
 'elpaish-keyring
 (elpaish-recipe-path "https://github.com/tychoish/elpaish.git")
 :source-dir "pkg"
 :branch "main"
 :files '("elpaish-keyring.el" "elpaish.pub.asc" "elpaish-keyring-pkg.el")
 :preflight-skip t
 :summary "GPG Keyring and trust anchors for ELPAish package archives"
 :url "https://github.com/tychoish/elpaish"
 :keywords '("package" "security" "maintenance" "elpa"))

(elpaish-register-package
 'elpaish
 (elpaish-recipe-path "https://github.com/tychoish/elpaish.git")
 :source-dir "pkg"
 :branch "main"
 :test-dir "test"
 :exclude-files '("elpaish-keyring-pkg.el")
 :summary "Multi-stream signed ELPA package archive builder and server"
 :url "https://github.com/tychoish/elpaish"
 :keywords '("tools" "elpa" "package" "distribution"))

(elpaish-register-package
 'telega-bot
 (elpaish-recipe-path "https://github.com/tychoish/telega-bot.git")
 :branch "main"
 :test-dir "test"
 :summary "High-level event-driven Telegram Bot engine with Telega"
 :url "https://github.com/tychoish/telega-bot"
 :keywords '("comm" "tools" "telegram"))

(elpaish-register-package
 'ollama-tailnet
 (elpaish-recipe-path "https://github.com/tychoish/ollama-tailnet.git")
 :branch "main"
 :test-dir "test"
 :summary "Ollama tailnet orchestration, gptel integration, and model dashboard in Emacs"
 :url "https://github.com/tychoish/ollama-tailnet"
 :keywords '("hypermedia" "tools" "ai" "tailscale" "systemd" "gptel"))

(elpaish-register-package
 'arch
 (elpaish-recipe-path "https://github.com/tychoish/arch.el.git")
 :branch "main"
 :test-dir "test"
 :preflight-skip '(package-lint checkdoc)
 :summary "Arch Linux package management UI, package sets, and ELPA manager in Emacs"
 :url "https://github.com/tychoish/arch.el"
 :keywords '("tools" "package" "arch" "elpa"))

(elpaish-register-package
 'mcpkit
 (elpaish-recipe-path "https://github.com/tychoish/mcpkit.el.git")
 :branch "main"
 :test-dir "test"
 :summary "Model Context Protocol (MCP) service framework"
 :url "https://github.com/tychoish/mcpkit.el"
 :keywords '("comm" "tools" "mcp" "rpc"))

(elpaish-register-package
 'denote-mcp
 (elpaish-recipe-path "https://github.com/tychoish/denote-mcp.git")
 :branch "main"
 :test-dir "test"
 :summary "Denote knowledge-base integration for Model Context Protocol (MCP)"
 :url "https://github.com/tychoish/denote-mcp"
 :keywords '("tools" "mcp" "denote" "notes"))

(elpaish-register-package
 'gptel-pup
 (elpaish-recipe-path "https://github.com/tychoish/gptel-pup.git")
 :branch "main"
 :test-dir "test"
 :summary "gptel backend for DataDog Pup CLI (pup acp serve / Bits AI)"
 :url "https://github.com/tychoish/gptel-pup"
 :keywords '("tools" "gptel" "llm" "datadog"))

(elpaish-register-package
 'denote-tree
 (elpaish-recipe-path "https://github.com/tychoish/denote-tree.git")
 :branch "main"
 :test-dir "test"
 :summary "Structural sequence tree manipulation, linting, and refactoring for Denote"
 :url "https://github.com/tychoish/denote-tree"
 :keywords '("docs" "denote" "sequence" "tools"))

(elpaish-register-package
 'denote-convert
 (elpaish-recipe-path "https://github.com/tychoish/denote-convert.git")
 :branch "main"
 :test-dir "test"
 :summary "File format translation and Org datetree importer for Denote"
 :url "https://github.com/tychoish/denote-convert"
 :keywords '("docs" "denote" "convenience" "tools"))

(elpaish-register-package
 'denote-dash
 (elpaish-recipe-path "https://github.com/tychoish/denote-dash.git")
 :branch "main"
 :test-dir "test"
 :summary "Unified tabulated-list browser, saved bookmark views, and dispatch menu for Denote"
 :url "https://github.com/tychoish/denote-dash"
 :keywords '("docs" "denote" "dashboard" "tools"))

(elpaish-register-package
 'denote-sync
 (elpaish-recipe-path "https://github.com/tychoish/denote-sync.git")
 :branch "main"
 :test-dir "test"
 :summary "Two-way sync between Denote notes and remote services"
 :url "https://github.com/tychoish/denote-sync"
 :keywords '("docs" "notion" "gdocs" "denote" "tools"))

(elpaish-register-package
 'eglot-test-at-point
 (elpaish-recipe-path "https://github.com/tychoish/eglot-test-at-point.git")
 :branch "main"
 :test-dir "test"
 :summary "Test discovery and test runner at point for Eglot"
 :url "https://github.com/tychoish/eglot-test-at-point"
 :keywords '("tools" "languages" "eglot" "testing"))

(elpaish-register-package
 'gen
 (elpaish-recipe-path "https://github.com/tychoish/gen.el.git")
 :branch "main"
 :test-dir "test"
 :summary "Generator iterators as lazy seq.el sequences"
 :url "https://github.com/tychoish/gen.el"
 :keywords '("extensions" "lisp" "sequences" "generators"))

(elpaish-register-package
 'tailscale
 (elpaish-recipe-path "https://github.com/tychoish/tailscale.el.git")
 :branch "main"
 :test-dir "test"
 :requires '(logx)
 :summary "Tailscale CLI integration and network control"
 :url "https://github.com/tychoish/tailscale.el"
 :keywords '("comm" "network" "tools"))

(elpaish-register-package
 'webx
 (elpaish-recipe-path "webx.el" "https://github.com/tychoish/webx.el.git")
 :branch "main"
 :test-dir "test"
 :files '("*.el" "scripts/bundle-dist.mjs" "package.json" "bun.lock"
          "assets/dist/*.mjs" "assets/dist/*.mjs.map")
 :build-requires '("bun")
 :build-command '(("bun" "install" "--frozen-lockfile")
                  ("bun" "run" "build:eli"))
 :requires '(web-server modus-themes annotated-completing-read logx)
 :summary "Lisp-first web application framework for Emacs"
 :url "https://github.com/tychoish/webx.el"
 :keywords '("comm" "hypermedia" "tools"))

(elpaish-register-package
 'commonmark-gfm
 (elpaish-recipe-path "commonmark-gfm.el" "https://github.com/kn66/commonmark-gfm.el.git")
 :mirror t
 :preflight-skip t ;; Upstream sources retain obsolete-macro warnings on Emacs 31+.
 :branch "main"
 :test-dir "test"
 :files '("*.el" "LICENSE" "NOTICE")
 :summary "Native CommonMark and GitHub Flavored Markdown parser and renderer"
 :url "https://github.com/kn66/commonmark-gfm.el"
 :keywords '("hypermedia" "markdown" "commonmark" "gfm"))

(elpaish-register-package
 'denote-web
 (elpaish-recipe-path "denote-web" "https://github.com/tychoish/denote-web.git")
 :branch "main"
 :test-dir "test"
 :files '("*.el" "assets/dist/*.mjs" "assets/dist/*.mjs.map")
 :build-requires '("bun" "emacs")
 :build-depends '(webx)
 :build-command '(("emacs" "-Q" "--batch"
                   "--eval"
                   "(let* ((parent (file-name-directory (directory-file-name default-directory)))
                           (webx (cond ((file-exists-p (expand-file-name \"webx/webx-build.el\" parent)) (expand-file-name \"webx\" parent))
                                       ((file-exists-p (expand-file-name \"webx.el/webx-build.el\" parent)) (expand-file-name \"webx.el\" parent)))))
                      (unless webx
                        (error \"Cannot locate webx checkout in %s\" parent))
                      (add-to-list 'load-path webx)
                      (require 'webx-build)
                      (webx-build-frontend default-directory))"))
 :requires '(denote denote-sequence webx commonmark-gfm logx)
 :summary "Mobile Denote browsing and capture on webx"
 :url "https://github.com/tychoish/denote-web"
 :keywords '("hypermedia" "outlines"))

(elpaish-register-package
 'orgx-web
 (elpaish-recipe-path "orgx-web" "https://github.com/tychoish/orgx-web.git")
 :branch "main"
 :test-dir "test"
 :files '("*.el" "assets/dist/*.mjs" "assets/dist/*.mjs.map")
 :build-requires '("bun" "emacs")
 :build-depends '(webx)
 :build-command '(("emacs" "-Q" "--batch"
                   "--eval"
                   "(let* ((parent (file-name-directory (directory-file-name default-directory)))
                           (webx (cond ((file-exists-p (expand-file-name \"webx/webx-build.el\" parent)) (expand-file-name \"webx\" parent))
                                       ((file-exists-p (expand-file-name \"webx.el/webx-build.el\" parent)) (expand-file-name \"webx.el\" parent)))))
                      (unless webx
                        (error \"Cannot locate webx checkout in %s\" parent))
                      (add-to-list 'load-path webx)
                      (require 'webx-build)
                      (webx-build-frontend default-directory))"))
 :requires '(orgx webx logx)
 :summary "Mobile Org capture shell and collapsible task explorer on webx"
 :url "https://github.com/tychoish/orgx-web"
 :keywords '("hypermedia" "outlines" "org" "capture"))

(elpaish-register-package
 'eliscript-mode
 (elpaish-recipe-path "https://github.com/femacs/eliscript.git")
 :mirror t
 :preflight-skip t
 :branch "master"
 :source-dir "editor"
 :summary "Major mode and REPL integration for Eliscript"
 :url "https://github.com/femacs/eliscript"
 :keywords '("languages" "lisp"))

(elpaish-register-package
 'org-docsgen
 (elpaish-recipe-path "https://github.com/tychoish/org-docsgen.git")
 :branch "main"
 :test-dir "test"
 :summary "Generate org API documentation from Emacs Lisp source"
 :url "https://github.com/tychoish/org-docsgen"
 :keywords '("docs" "lisp" "org" "tools"))

(elpaish-register-package
 'builder
 (elpaish-recipe-path "https://github.com/tychoish/builder.git")
 :branch "main"
 :test-dir "test"
 :summary "Project compilation runner, candidate discovery, and isolation engine"
 :url "https://github.com/tychoish/builder"
 :keywords '("tools" "compilation" "processes"))

(elpaish-register-package
 'orgx
 (elpaish-recipe-path "https://github.com/tychoish/orgx.git")
 :source-dir "lisp"
 :branch "main"
 :test-dir "test"
 :summary "Personal org-mode extensions, navigation, and capture shell"
 :url "https://github.com/tychoish/orgx"
 :keywords '("org" "convenience"))

(elpaish-register-package
 'minaid
 (elpaish-recipe-path "https://github.com/tychoish/minaid.git")
 :branch "main"
 :test-dir "test"
 :summary "Unified minad completion and selection stack"
 :url "https://github.com/tychoish/minaid"
 :keywords '("convenience" "completion" "matching" "tools"))

(elpaish-register-package
 'overmark
 (elpaish-recipe-path "https://github.com/tychoish/overmark.git")
 :branch "main"
 :test-dir "test"
 :summary "Buffer-rendering overlay and markup helpers"
 :url "https://github.com/tychoish/overmark"
 :keywords '("convenience" "faces" "matching"))

(elpaish-register-package
 'eglox
 (elpaish-recipe-path "https://github.com/tychoish/eglox.git")
 :branch "main"
 :test-dir "test"
 :preflight-skip '(package-lint checkdoc)
 :summary "Eglot extensions, throttled activation, and server lifecycle management"
 :url "https://github.com/tychoish/eglox"
 :keywords '("languages" "tools" "lsp" "eglot"))

(elpaish-register-package
 'grepx
 (elpaish-recipe-path "https://github.com/tychoish/grepx.git")
 :branch "main"
 :test-dir "test"
 :preflight-skip '(package-lint checkdoc)
 :requires '(deadgrep consult annotated-completing-read)
 :summary "Unified grep, ripgrep, and search interface"
 :url "https://github.com/tychoish/grepx"
 :keywords '("matching" "tools"))

(elpaish-register-package
 'chex
 (elpaish-recipe-path "https://github.com/tychoish/chex.git")
 :branch "main"
 :test-dir "test"
 :preflight-skip '(package-lint checkdoc)
 :requires '(flycheck flycheck-aspell flycheck-eglot flycheck-vale flyspell-correct consult-flycheck consult-flyspell)
 :summary "Checking, spelling, and diagnostics integration"
 :url "https://github.com/tychoish/chex"
 :keywords '("convenience" "tools" "languages"))

(elpaish-register-package
 'clix
 (elpaish-recipe-path "https://github.com/tychoish/clix.git")
 :branch "main"
 :test-dir "test"
 :preflight-skip '(package-lint checkdoc)
 :summary "Command-line interface and subcommand extensions"
 :url "https://github.com/tychoish/clix"
 :keywords '("convenience" "tools" "processes"))

(elpaish-register-package
 'hud-modeline
 (elpaish-recipe-path "https://github.com/tychoish/hud-modeline.git")
 :branch "main"
 :test-dir "test"
 :preflight-skip '(package-lint checkdoc)
 :requires '(delight nerd-icons annotated-completing-read)
 :summary "Modular and lightweight HUD modeline engine"
 :url "https://github.com/tychoish/hud-modeline"
 :keywords '("convenience" "faces" "mode-line"))

(elpaish-register-package
 'telegax
 (elpaish-recipe-path "https://github.com/tychoish/telegax.git")
 :branch "main"
 :test-dir "test"
 :preflight-skip '(package-lint checkdoc)
 :requires '(sprite telega alert)
 :summary "Telega desktop, sleep, and daemon lifecycle integration"
 :url "https://github.com/tychoish/telegax"
 :keywords '("convenience" "comm" "processes"))

(elpaish-register-package
 'logx
 (elpaish-recipe-path "https://github.com/tychoish/logx.git")
 :branch "main"
 :test-dir "test"
 :requires nil
 :summary "Structured logging framework and line-oriented JSON viewer"
 :url "https://github.com/tychoish/logx"
 :keywords '("tools" "convenience" "logging"))

(elpaish-register-package
 'mailx
 (elpaish-recipe-path "https://github.com/tychoish/mailx.git")
 :branch "main"
 :test-dir "test"
 :requires '(hitl mcpkit annotated-completing-read)
 :info-files "docs/mailx.org"
 :summary "Declarative mail routing, classification, attention views, and bulk triage"
 :url "https://github.com/tychoish/mailx"
 :keywords '("mail" "convenience" "tools"))

(elpaish-register-package
 'stax
 (elpaish-recipe-path "stax.el" "https://github.com/tychoish/stax.el.git")
 :branch "main"
 :test-dir "test"
 :requires '(annotated-completing-read alert compat transient hitl mcpkit)
 :summary "Curated working contexts and reminders"
 :url "https://github.com/tychoish/stax.el"
 :keywords '("tools" "convenience"))

(elpaish-register-package
 'systemctl
 (elpaish-recipe-path "https://github.com/Stebalien/systemctl.el.git")
 :mirror t
 :preflight-skip t
 :branch "master"
 :summary "Control systemd over D-Bus"
 :url "https://github.com/Stebalien/systemctl.el"
 :keywords '("systemd" "unix" "tools"))

(let ((eaf-file (expand-file-name
                 "eaf-packages.el"
                 (file-name-directory (or load-file-name buffer-file-name default-directory)))))
  (when (file-exists-p eaf-file)
    (load eaf-file nil t)))

(provide 'packages)
;;; packages.el ends here
