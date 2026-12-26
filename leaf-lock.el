;;; leaf-lock.el --- Pin packages declared with leaf -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Require this module before expanding leaf forms.  Use `leaf-lock-write'
;; to record installed versions and `leaf-lock-load' to enforce them.

;;; Code:

(require 'package)
(require 'leaf)

(unless (and (fboundp 'package-desc-version)
             (fboundp 'package-desc-dir)
             (fboundp 'package-desc-archive))
  (error "Leaf locking requires package descriptors from Emacs 24.4 or newer"))

(defvar leaf-lock-file (expand-file-name "leaf-lock.eld" user-emacs-directory)
  "Default file for leaf package pins.")

(defvar leaf-lock--requests nil
  "Packages requested by evaluated leaf forms and their source kinds.")

(defvar leaf-lock--pins nil
  "Loaded (PACKAGE KIND VERSION) records, or nil before loading.")

(defvar leaf-lock--loaded nil
  "Non-nil when enforcing a lock, including an empty lock.")

(defun leaf-lock--validate (records)
  "Check RECORDS and return them sorted by package name."
  (let (seen)
    (dolist (item records)
      (unless (and (listp item) (= (length item) 3)
                   (symbolp (car item)) (car item)
                   (not (keywordp (car item)))
                   (eq (car item) (intern (symbol-name (car item))))
                   (not (memq (car item) seen))
                   (stringp (nth 2 item))
                   (pcase (cadr item)
                     (:ensure
                      (equal (nth 2 item)
                             (package-version-join
                              (version-to-list (nth 2 item)))))
                     (:vc
                      (let ((case-fold-search nil))
                        (string-match-p
                         "\\`[0-9a-f]\\{40\\}\\(?:[0-9a-f]\\{24\\}\\)?\\'"
                         (nth 2 item))))))
        (error "Invalid or duplicate leaf lock entry: %S" item))
      (push (car item) seen)))
  (sort records (lambda (a b) (string< (car a) (car b)))))

(defun leaf-lock-load (&optional file)
  "Read pins from FILE or `leaf-lock-file' as data and enable enforcement."
  (interactive)
  (let ((records
         (with-temp-buffer
           (insert-file-contents (or file leaf-lock-file))
           (let* ((read-circle nil)
                  (data (read (current-buffer))))
             (skip-chars-forward " \t\r\n")
             (unless (and (eobp) (listp data))
               (error "Expected one list of leaf lock entries"))
             (leaf-lock--validate data)))))
    (setq leaf-lock--pins records
          leaf-lock--loaded t)
    records))

(defun leaf-lock--current (pkg kind)
  "Return the installed pin for PKG of source KIND."
  (let ((desc (cadr (assq pkg package-alist))))
    (unless desc (error "No installed package descriptor for %s" pkg))
    (unless (eq (eq kind :vc) (eq (package-desc-kind desc) 'vc))
      (error "Wrong package source for %s (expected %s)" pkg kind))
    (if (eq kind :ensure)
        (package-version-join (package-desc-version desc))
      (let ((default-directory (file-name-as-directory (package-desc-dir desc))))
        (unless (file-exists-p (expand-file-name ".git"))
          (error "No Git checkout for %s" pkg))
        (with-temp-buffer
          (unless (zerop (process-file "git" nil t nil "rev-parse" "--verify" "HEAD"))
            (error "Cannot resolve Git HEAD for %s" pkg))
          (buffer-substring-no-properties (point-min) (1- (point-max))))))))

(defun leaf-lock-write (&optional file)
  "Write installed pins for evaluated declarations to FILE or `leaf-lock-file'.
Return the sorted records.  This does not enable enforcement."
  (interactive)
  (let ((records
         (leaf-lock--validate
          (mapcar (lambda (request)
                    (list (car request) (cdr request)
                          (leaf-lock--current (car request) (cdr request))))
                  leaf-lock--requests)))
        (print-length nil) (print-level nil) (print-circle nil)
        (coding-system-for-write 'utf-8-unix))
    (with-temp-file (or file leaf-lock-file)
      (insert "(\n")
      (dolist (entry records)
        (insert " " (prin1-to-string entry) "\n"))
      (insert ")\n"))
    records))

(defun leaf-lock--check (entry)
  "Signal an error if the installed package differs from ENTRY."
  (let ((actual (leaf-lock--current (car entry) (cadr entry))))
    (unless (equal actual (nth 2 entry))
      (error "Leaf lock mismatch for %s: expected %s, found %s"
             (car entry) (nth 2 entry) actual))))

(defun leaf-lock--pin (pkg kind)
  "Return the loaded pin matching PKG and KIND or signal an error."
  (let ((pin (assq pkg leaf-lock--pins)))
    (unless (eq kind (cadr pin))
      (error "No %s lock entry for %s" kind pkg))
    pin))

(defun leaf-lock-verify (&optional file)
  "Verify all loaded pins, loading FILE first if supplied.
Return t on success and signal an error for a missing or mismatched pin."
  (interactive)
  (when file (leaf-lock-load file))
  (unless leaf-lock--loaded (error "No leaf lock loaded"))
  (dolist (request leaf-lock--requests)
    (leaf-lock--pin (car request) (cdr request)))
  (mapc #'leaf-lock--check leaf-lock--pins)
  t)

(defun leaf-lock--archive (pkg version archive)
  "Find PKG at VERSION respecting optional ARCHIVE."
  (catch 'found
    (dolist (desc (cdr (assq pkg package-archive-contents)))
      (when (and (equal version (package-version-join (package-desc-version desc)))
                 (or (null archive) (equal archive (package-desc-archive desc))))
        (throw 'found desc)))))

(declare-function package-vc-install "package-vc")

(defun leaf-lock--prepare (pkg kind options)
  "Record PKG of KIND and enforce any loaded lock using OPTIONS.
OPTIONS is the archive name or the normalized VC option list."
  (let ((request (assq pkg leaf-lock--requests)))
    (when (and request (not (eq kind (cdr request))))
      (error "Conflicting leaf package sources for %s" pkg))
    (unless request (push (cons pkg kind) leaf-lock--requests)))
  (when leaf-lock--loaded
    (let ((pin (leaf-lock--pin pkg kind)))
      (unless (package-installed-p pkg)
        (let ((version (nth 2 pin)))
          (if (eq kind :vc)
              (package-vc-install (if options (cons pkg options) pkg) version)
            (package-install
             (or (leaf-lock--archive pkg version options)
                 (progn
                   (package-refresh-contents)
                   (leaf-lock--archive pkg version options))
                 (error "Locked version %s of %s unavailable" version pkg))))))
      (leaf-lock--check pin))))

(provide 'leaf-lock)
;;; leaf-lock.el ends here
