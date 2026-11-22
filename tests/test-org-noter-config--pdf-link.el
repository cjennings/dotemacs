;;; test-org-noter-config--pdf-link.el --- pdf: link registration -*- lexical-binding: t; -*-

;;; Commentary:
;; The pdf: link type must be registered as soon as Org's link library
;; loads, not after the first PDF is opened.  The bug lived in the state
;; "Org loaded, pdf-tools never loaded", so every registration test here
;; asserts that state before checking the link.

;;; Code:

(require 'ert)
(require 'cl-lib)

(add-to-list 'load-path (expand-file-name "modules" user-emacs-directory))
(require 'org-noter-config)
(require 'ol)

(ert-deftest test-org-noter-pdf-link-registered-without-pdf-tools ()
  "Normal: pdf: follows through org-pdftools with pdf-tools never loaded."
  (should-not (featurep 'pdf-tools))
  (should-not (featurep 'org-pdftools))
  (should (eq (org-link-get-parameter "pdf" :follow) #'org-pdftools-open)))

(ert-deftest test-org-noter-pdf-link-registers-all-handlers ()
  "Normal: complete, store, and export handlers are registered too."
  (should (eq (org-link-get-parameter "pdf" :complete)
              #'org-pdftools-complete-link))
  (should (eq (org-link-get-parameter "pdf" :store)
              #'cj/org-pdftools--store-link))
  (should (eq (org-link-get-parameter "pdf" :export)
              #'org-pdftools-export)))

(ert-deftest test-org-noter-pdf-link-registration-is-idempotent ()
  "Boundary: registering twice leaves one pdf entry."
  (cj/org-pdftools-register-link)
  (cj/org-pdftools-register-link)
  (should (= 1 (cl-count "pdf" org-link-parameters
                         :key #'car :test #'equal))))

(ert-deftest test-org-noter-pdf-store-ignores-other-buffers ()
  "Error: outside a PDF buffer the store handler declines and loads nothing."
  (let (called)
    (cl-letf (((symbol-function 'org-pdftools-store-link)
               (lambda (&rest _) (setq called t) 'stored)))
      (with-temp-buffer
        (should-not (cj/org-pdftools--store-link))
        (should-not called)))))

(ert-deftest test-org-noter-pdf-store-delegates-in-pdf-buffers ()
  "Normal: PDF view and PDF occur buffers hand off to org-pdftools."
  (dolist (mode '(pdf-view-mode pdf-occur-buffer-mode))
    (let (called)
      (cl-letf (((symbol-function 'org-pdftools-store-link)
                 (lambda (&rest _) (setq called t) 'stored)))
        (with-temp-buffer
          (setq major-mode mode)
          (should (eq 'stored (cj/org-pdftools--store-link)))
          (should called))))))

(provide 'test-org-noter-config--pdf-link)
;;; test-org-noter-config--pdf-link.el ends here
