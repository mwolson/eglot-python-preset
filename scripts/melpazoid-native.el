;; melpazoid-native.el --- Run melpazoid.el natively without Docker -*- lexical-binding: t; -*-

(require 'package)

(let* ((topdir (expand-file-name (or (nth 0 argv) default-directory)))
       (melpazoid-el (expand-file-name (or (nth 1 argv)
                                           (error "Missing melpazoid.el path"))))
       (work-dir (expand-file-name (or (nth 2 argv)
                                       (error "Missing work directory")))))
  (setq package-user-dir (expand-file-name "tmp/package-lint-elpa" topdir))
  (setq package-archives '(("gnu" . "https://elpa.gnu.org/packages/")
                           ("nongnu" . "https://elpa.nongnu.org/nongnu/")
                           ("melpa" . "https://melpa.org/packages/")))
  (package-initialize)
  (unless (and (package-installed-p 'package-lint)
               (package-installed-p 'pkg-info))
    (package-refresh-contents)
    (dolist (pkg '(package-lint pkg-info))
      (unless (package-installed-p pkg)
        (package-install pkg))))
  (let ((default-directory (file-name-as-directory work-dir)))
    (load melpazoid-el nil t)))

(provide 'melpazoid-native)
;;; melpazoid-native.el ends here
