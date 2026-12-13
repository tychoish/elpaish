;;; eaf-packages.el --- EAF package recipes for ELPAish -*- lexical-binding: t; -*-

;; Author: tychoish
;; Keywords: tools, elpa, package, eaf

;;; Commentary:
;; Curated Emacs Application Framework (EAF) core and application recipes
;; published exclusively to the opt-in `eaf' release stream.  Loaded by
;; `packages.el'.

;;; Code:

(require 'elpaish)
(require 'elpaish-recipes)

(elpaish-register-package
 'eaf
 (elpaish-recipe-path "emacs-application-framework"
                      "https://github.com/emacs-eaf/emacs-application-framework.git")
 :mirror t
 :branch "master"
 :streams '(eaf)
 :files '("eaf.el" "eaf.py" "core" "extension" "img"
          "dependencies.json" "applications.json"
          "install-eaf.py" "sync-eaf-resources.py")
 :preflight-skip t
 :setup '(:manifest "dependencies.json" :venv-group "eaf" :python-entry "eaf.py")
 :summary "Emacs Application Framework core runtime"
 :url "https://github.com/emacs-eaf/emacs-application-framework"
 :keywords '("applications" "eaf" "multimedia"))

(elpaish-register-package
 'eaf-browser
 (elpaish-recipe-path "https://github.com/emacs-eaf/eaf-browser.git")
 :mirror t
 :branch "master"
 :streams '(eaf)
 :requires '((eaf "0.5"))
 :files '("eaf-browser.el" "buffer.py" "dependencies.json"
          "package.json" "package-lock.json" "easylist.txt" "aria2-ng")
 :preflight-skip t
 :setup '(:manifest "dependencies.json" :venv-group "eaf")
 :summary "EAF QtWebEngine browser application"
 :url "https://github.com/emacs-eaf/eaf-browser"
 :keywords '("applications" "eaf" "web"))

(elpaish-register-package
 'eaf-video-player
 (elpaish-recipe-path "https://github.com/emacs-eaf/eaf-video-player.git")
 :mirror t
 :branch "master"
 :streams '(eaf)
 :requires '((eaf "0.5"))
 :files '("eaf-video-player.el" "buffer.py")
 :preflight-skip t
 :setup '(:venv-group "eaf")
 :summary "EAF multimedia video player application"
 :url "https://github.com/emacs-eaf/eaf-video-player"
 :keywords '("applications" "eaf" "multimedia"))

(elpaish-register-package
 'eaf-markdown-previewer
 (elpaish-recipe-path "https://github.com/emacs-eaf/eaf-markdown-previewer.git")
 :mirror t
 :branch "master"
 :streams '(eaf)
 :requires '((eaf "0.5"))
 :files '("eaf-markdown-previewer.el" "buffer.py" "dependencies.json"
          "package.json" "package-lock.json" "render.js" "demo.md")
 :preflight-skip t
 :setup '(:manifest "dependencies.json" :venv-group "eaf")
 :summary "EAF live Markdown preview application"
 :url "https://github.com/emacs-eaf/eaf-markdown-previewer"
 :keywords '("applications" "eaf" "markdown"))

(elpaish-register-package
 'eaf-org-previewer
 (elpaish-recipe-path "https://github.com/emacs-eaf/eaf-org-previewer.git")
 :mirror t
 :branch "master"
 :streams '(eaf)
 :requires '((eaf "0.5"))
 :files '("eaf-org-previewer.el" "buffer.py" "dependencies.json"
          "package.json" "package-lock.json")
 :preflight-skip t
 :setup '(:manifest "dependencies.json" :venv-group "eaf")
 :summary "EAF live Org-mode preview application"
 :url "https://github.com/emacs-eaf/eaf-org-previewer"
 :keywords '("applications" "eaf" "org"))

(elpaish-register-package
 'eaf-camera
 (elpaish-recipe-path "https://github.com/emacs-eaf/eaf-camera.git")
 :mirror t
 :branch "master"
 :streams '(eaf)
 :requires '((eaf "0.5"))
 :files '("eaf-camera.el" "buffer.py" "dependencies.json"
          "package.json" "package-lock.json" "babel.config.js" "src")
 :preflight-skip t
 :setup '(:manifest "dependencies.json" :venv-group "eaf")
 :summary "EAF webcam and camera capture application"
 :url "https://github.com/emacs-eaf/eaf-camera"
 :keywords '("applications" "eaf" "multimedia"))

(elpaish-register-package
 'eaf-airshare
 (elpaish-recipe-path "https://github.com/emacs-eaf/eaf-airshare.git")
 :mirror t
 :branch "master"
 :streams '(eaf)
 :requires '((eaf "0.5"))
 :files '("eaf-airshare.el" "buffer.py" "dependencies.json")
 :preflight-skip t
 :setup '(:manifest "dependencies.json" :venv-group "eaf")
 :summary "EAF QR code LAN text sharing application"
 :url "https://github.com/emacs-eaf/eaf-airshare"
 :keywords '("applications" "eaf" "comm"))

(provide 'eaf-packages)
;;; eaf-packages.el ends here
