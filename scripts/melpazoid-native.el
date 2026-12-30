;; melpazoid-native.el --- Run melpazoid.el natively without Docker -*- lexical-binding: t; -*-

(require 'package)

(let* ((topdir (expand-file-name (or (nth 0 argv) default-directory)))
       (melpazoid-el (expand-file-name (or (nth 1 argv)
                                           (error "Missing melpazoid.el path"))))
       (work-dir (expand-file-name (or (nth 2 argv)
                                       (error "Missing work directory"))))
       (elpa-dir (expand-file-name "tmp/package-lint-elpa" topdir))
       (emacs-home (file-name-as-directory
                    (expand-file-name ".emacs-home" work-dir))))
  (make-directory elpa-dir t)
  (make-directory emacs-home t)
  (make-symbolic-link elpa-dir (expand-file-name "elpa" emacs-home))
  (setq user-emacs-directory emacs-home
        package-user-dir elpa-dir
        package-archives '(("gnu" . "https://elpa.gnu.org/packages/")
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
