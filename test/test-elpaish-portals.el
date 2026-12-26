;;; test-elpaish-portals.el --- Catalog navigation tests -*- lexical-binding: t; -*-
;;; Commentary:
;; Landing-page sections do not change archive publishing semantics.
;;; Code:
(require 'ert)
(add-to-list 'load-path
             (expand-file-name "../pkg" (file-name-directory (or load-file-name buffer-file-name))))
(require 'elpaish-website)

(ert-deftest elpaish-portals-groups ()
  (let* ((elpaish-website-portals nil)
         (sections (elpaish-website--landing-sections))
         (release (car sections))
         (collections (cadr sections)))
    (should (= 2 (length sections)))
    (should (dom-by-tag release 'h3))
    (should (dom-by-tag collections 'h3))
    (should (equal "Release streams" (dom-text (car (dom-by-tag release 'h2)))))
    (should (equal "Opt-in collections" (dom-text (car (dom-by-tag collections 'h2)))))
    (should (seq-some (lambda (link) (equal "eaf/" (dom-attr link 'href)))
                      (dom-by-tag collections 'a)))
    (should-not (seq-some (lambda (link) (equal "eaf/" (dom-attr link 'href)))
                          (dom-by-tag release 'a)))))

(ert-deftest elpaish-portals-optional-catalog ()
  (let* ((elpaish-website-portals '(("Android" "android/index.html" "Android catalog")
                                    ("Documentation" "docs/index.html" "Guides")))
         (sections (elpaish-website--landing-sections))
         (portals (car (last sections))))
    (should (= 3 (length sections)))
    (should (equal '("android/index.html" "docs/index.html")
                   (delete-dups (mapcar (lambda (link) (dom-attr link 'href))
                                        (dom-by-tag portals 'a)))))))

(provide 'test-elpaish-portals)
;;; test-elpaish-portals.el ends here
