;;; leaf-lock-tests.el --- Lock and compiled init tests -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Offline tests for package declarations and standalone byte code.

;;; Code:

(require 'ert)
(require 'bytecomp)
(require 'leaf-lock)

(defmacro leaf-lock-test--with-state (&rest body)
  "Run BODY with a temporary lock and isolated package state."
  (declare (indent 0))
  `(let ((leaf-lock-file (make-temp-file "leaf-lock"))
         (leaf-lock--requests nil)
         (leaf-lock--loaded nil)
         (leaf-lock--pins nil)
         (package-selected-packages nil)
         (package-archive-contents nil)
         (package-alist nil))
     (unwind-protect (progn ,@body)
       (delete-file leaf-lock-file))))

(ert-deftest leaf-lock-round-trip ()
  (leaf-lock-test--with-state
   (let ((package-alist
          (list (list 'zed (package-desc-create :name 'zed :version '(2 1)))
                (list 'abc (package-desc-create :name 'abc :version '(1 0)))
                (list 'unused (package-desc-create :version '(3))))))
     (cl-letf (((symbol-function 'package-installed-p) (lambda (&rest _) t)))
       (leaf zed :ensure t abc zed))
     (should (equal (leaf-lock-write)
                    '((abc :ensure "1.0") (zed :ensure "2.1"))))
     (let ((first (with-temp-buffer
                    (insert-file-contents leaf-lock-file)
                    (buffer-string))))
       (setq leaf-lock--requests (reverse leaf-lock--requests))
       (leaf-lock-write)
       (should (equal first (with-temp-buffer
                              (insert-file-contents leaf-lock-file)
                              (buffer-string)))))
     (should (leaf-lock-verify leaf-lock-file))
     (setf (package-desc-version (cadr (assq 'zed package-alist))) '(2 2))
     (should-error (leaf-lock-verify))
     (setq package-alist nil)
     (should-error (leaf-lock-verify)))))

(ert-deftest leaf-lock-invalid-data ()
  (leaf-lock-test--with-state
   (should-error (leaf-lock-verify))
   (leaf-lock-write)
   (leaf-lock-load)
   (should-error (leaf-lock--prepare 'foo :ensure nil))
   (should-error (leaf-lock-verify))
   (dolist (data '("" "((x :ensure \"1\") (x :ensure \"2\"))"
                   "((x :vc \"main\"))" "((x :ensure 3))" "((x :other \"1\"))"
                   "((x :ensure \"1\" nil))" "() (error \"extra\")"
                   "(setq leaf-lock--loaded nil)" "#1=(#1#)"))
     (with-temp-file leaf-lock-file (insert data))
     (should-error (leaf-lock-load))
     (should leaf-lock--loaded)
     (should-not leaf-lock--pins))))

(ert-deftest leaf-lock-install-exact-archive-version ()
  (leaf-lock-test--with-state
   (let* ((expected (package-desc-create :name 'foo :archive "stable" :version '(1)))
          (package-archive-contents
           (list (list 'foo (package-desc-create :archive "stable" :version '(2))
                       (package-desc-create :archive "other" :version '(1))
                       expected)))
          (leaf-lock--loaded t)
          (leaf-lock--pins '((foo :ensure "1"))))
     (cl-letf (((symbol-function 'package-installed-p)
                (lambda (pkg &rest _) (assq pkg package-alist)))
               ((symbol-function 'package-install)
                (lambda (desc &rest _)
                  (should (eq expected desc))
                  (setq package-alist (list (list 'foo desc)))))
               ((symbol-function 'package-refresh-contents) #'ignore))
       (leaf-handler-package foo foo stable)
       (should (leaf-lock-verify))
       (setq package-alist nil package-archive-contents nil)
       (should-error (leaf-lock--prepare 'foo :ensure nil))
       (should-error (leaf-lock--prepare 'foo :vc nil))))))

(ert-deftest leaf-lock-installed-mismatch ()
  (leaf-lock-test--with-state
   (let ((leaf-lock--loaded t)
         (leaf-lock--pins '((foo :ensure "1")))
         (package-alist (list (list 'foo (package-desc-create :version '(2)))))
         (installed nil))
     (cl-letf (((symbol-function 'package-installed-p) (lambda (&rest _) t))
               ((symbol-function 'package-install)
                (lambda (&rest _) (setq installed t))))
       (should-error (leaf-handler-package foo foo nil))
       (should-not installed)
       (should-error (leaf-lock--prepare 'foo :vc nil))))))

(ert-deftest leaf-lock-vc-checkout ()
  (skip-unless (and (fboundp 'package-vc-install) (executable-find "git")))
  (leaf-lock-test--with-state
   (let* ((dir (make-temp-file "leaf-git" t))
          (default-directory dir)
          (desc (package-desc-create :name 'foo :kind 'vc :dir dir))
          (package-alist (list (list 'foo desc))))
     (unwind-protect
         (progn
           (should (= 0 (call-process "git" nil nil nil "init" "-q")))
           (cl-flet ((commit ()
                       (should (= 0 (call-process
                                     "git" nil nil nil "-c" "user.name=Test"
                                     "-c" "user.email=test@example.org"
                                     "commit" "--allow-empty" "-m" "Test")))))
             (commit)
             (leaf-lock--prepare 'foo :vc nil)
             (leaf-lock-write)
             (leaf-lock-load)
             (setq package-alist nil)
             (cl-letf (((symbol-function 'package-vc-install)
                        (lambda (spec rev &rest _)
                          (should (equal spec '(foo :url "local")))
                          (should (equal rev (nth 2 (car leaf-lock--pins))))
                          (setq package-alist (list (list 'foo desc))))))
               (leaf-handler-vc foo (foo (:url "local") :last-release)))
             (should (leaf-lock-verify))
             (commit)
             (should-error (leaf-lock-verify))))
       (delete-directory dir t)))))

(ert-deftest leaf-repeat-map-standalone ()
  (let* ((file (make-temp-file "leaf-init" nil ".el"))
         (compiled (byte-compile-dest-file file)))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert ";;; -*- lexical-binding: t; -*-\n"
                    "(eval-when-compile (require 'leaf))\n"
                    "(leaf demo :repeat-map (demo-map (\"n\" . next-line)"
                    " :exit (\"q\" . quit-window)"
                    " :continue-only (\"p\" . previous-line)))\n"))
          (should (byte-compile-file file))
          (with-temp-buffer
            (let ((status
                   (call-process
                    (or (getenv "LEAF_TEST_EMACS")
                        (expand-file-name invocation-name invocation-directory))
                    nil t nil "-Q" "--batch" "-l" compiled "-l" compiled
                    "--eval"
                    (prin1-to-string
                     '(unless (and (not (featurep 'leaf))
                                   (eq (lookup-key demo-map "n") 'next-line)
                                   (eq (lookup-key demo-map "p") 'previous-line)
                                   (eq (lookup-key demo-map "q") 'quit-window)
                                   (eq (get 'next-line 'repeat-map) 'demo-map)
                                   (not (eq (get 'quit-window 'repeat-map) 'demo-map))
                                   (equal (get 'previous-line 'repeat-continue)
                                          '(demo-map)))
                        (error "Standalone repeat map failed"))))))
              (should (equal (list status (unless (eq status 0) (buffer-string)))
                             '(0 nil))))))
      (delete-file file)
      (when (file-exists-p compiled) (delete-file compiled)))))

;;; leaf-lock-tests.el ends here
