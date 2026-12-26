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
         (elpaish-website-special-collections '(eaf))
         (sections (elpaish-website--landing-sections))
         (release (car sections))
         (collections (cadr sections)))
    (should (= 2 (length sections)))
    (should (dom-by-tag release 'h3))
    (should (dom-by-tag collections 'h3))
    (should (equal "Release streams" (dom-text (car (dom-by-tag release 'h2)))))
    (should (equal "Special collections" (dom-text (car (dom-by-tag collections 'h2)))))
    (should (seq-some (lambda (link) (equal "eaf/" (dom-attr link 'href)))
                      (dom-by-tag collections 'a)))
    (should-not (seq-some (lambda (link) (equal "eaf/" (dom-attr link 'href)))
                          (dom-by-tag release 'a)))))

(ert-deftest elpaish-portals-optional-catalog ()
  (let* ((elpaish-website-special-collections '(eaf))
         (elpaish-website-portals '(("Android" "android/index.html" "Android catalog")
                                    ("Documentation" "docs/index.html" "Guides")))
         (sections (elpaish-website--landing-sections))
         (portals (car (last sections))))
    (should (= 3 (length sections)))
    (should (equal '("android/index.html" "docs/index.html")
                   (delete-dups (mapcar (lambda (link) (dom-attr link 'href))
                                        (dom-by-tag portals 'a)))))))

(ert-deftest elpaish-portals-hide-empty-collections ()
  (let ((elpaish-website-special-collections nil)
        (elpaish-website-portals nil)
        (elpaish-registry (make-hash-table :test #'equal))
        (root (make-temp-file "elpaish-empty-collections-" t)))
    (unwind-protect
        (progn
          (should (= 1 (length (elpaish-website--landing-sections root))))
          (make-directory (expand-file-name "eaf" root))
          (with-temp-file (expand-file-name "eaf/index.html" root) (insert "empty"))
          (should-not (elpaish-website--collection-visible-p 'eaf root))
          (with-temp-file (expand-file-name "eaf/test-1.0.tar" root) (insert "artifact"))
          (should (elpaish-website--collection-visible-p 'eaf root))
          (should (= 2 (length (elpaish-website--landing-sections root)))))
      (delete-directory root t))))

(ert-deftest elpaish-portals-built-registry-collection ()
  (let ((elpaish-website-special-collections nil)
        (elpaish-registry (make-hash-table :test #'equal))
        (root (make-temp-file "elpaish-built-collection-" t)))
    (unwind-protect
        (progn
          (setf (map-elt elpaish-registry "test")
                (elpaish-recipe-create :name "test" :built-versions '((eaf . "1.0"))))
          (should (elpaish-website--collection-visible-p 'eaf root)))
      (delete-directory root t))))

(provide 'test-elpaish-portals)
;;; test-elpaish-portals.el ends here
