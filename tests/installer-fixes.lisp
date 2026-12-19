(defpackage #:rove/tests/installer-fixes
  (:use #:cl #:rove))
(in-package #:rove/tests/installer-fixes)

#+(and sbcl unix)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-posix))

(defun installer-script (name)
  (namestring (merge-pathnames name (asdf:system-source-directory "rove"))))

(defun call-in-fixture (root environment arguments)
  (uiop:run-program (append (list "env" "-i"
                                  (format nil "HOME=~A" root)
                                  (format nil "TMPDIR=~A" root)
                                  (format nil "PATH=~A" (uiop:getenv "PATH")))
                            environment arguments)
                    :directory root :output :string :error-output :output
                    :ignore-error-status t))

(defmacro with-installer-fixture ((root) &body body)
  `(uiop:with-temporary-file (:pathname marker :prefix "rove-installer-")
     (let ((,root (uiop:ensure-directory-pathname
                   (make-pathname :type "fixture" :defaults marker))))
       (unwind-protect
            (progn
              (ensure-directories-exist ,root)
              (setf ,root (truename ,root))
              ,@body)
         (uiop:delete-directory-tree ,root :validate t :if-does-not-exist :ignore)))))

(defun write-fixture (root name contents)
  (let ((path (merge-pathnames name root)))
    (ensure-directories-exist path)
    (with-open-file (stream path :direction :output :if-exists :supersede)
      (write-line contents stream))
    (namestring path)))

(defun command-succeeds (root environment &rest arguments)
  (multiple-value-bind (output errors status)
      (call-in-fixture root environment arguments)
    (declare (ignore errors))
    (ok (zerop status) output)))

(defun command-fails (root environment &rest arguments)
  (multiple-value-bind (output errors status)
      (call-in-fixture root environment arguments)
    (declare (ignore errors))
    (ok (not (zerop status)) output)))

(defun fixture-path (root name)
  (namestring (merge-pathnames name root)))

#+(and sbcl unix)
(defun entry-metadata (path)
  (handler-case (sb-posix:lstat path)
    (sb-posix:syscall-error (condition)
      (unless (member (sb-posix:syscall-errno condition)
                      (list sb-posix:enoent sb-posix:enotdir))
        (error condition)))))

#+(and sbcl unix)
(defun symbolic-link-p (path)
  (let ((metadata (entry-metadata path)))
    (and metadata (sb-posix:s-islnk (sb-posix:stat-mode metadata)))))

#+(and sbcl unix)
(defun directory-entry-names (path)
  (let ((directory (sb-posix:opendir path)))
    (unwind-protect
         (loop for entry = (sb-posix:readdir directory)
               until (sb-alien:null-alien entry)
               for name = (sb-posix:dirent-name entry)
               unless (member name '("." "..") :test #'string=)
                 collect name)
      (sb-posix:closedir directory))))

(defun archive-environment (root archive &rest settings)
  (append (list (format nil "ROVE_HOME=~Ainstall home" root)
                (format nil "ROVE_ARCHIVE=file://~A~A.tar.gz" root archive)
                (format nil "PATH=~Atools:~A" root (uiop:getenv "PATH")))
          settings))

(defun install-archive (root environment)
  (command-succeeds root environment "sh" (installer-script "scripts/rove-installer.sh")))

(defun uninstall-archive (root environment)
  (command-succeeds root environment "sh" (installer-script "scripts/rove-uninstaller.sh")))

(defun tool-executable (tool)
  (uiop:run-program (list "sh" "-c" "command -v \"$1\"" "sh" tool)
                    :output '(:string :stripped t)))

(defun tool-wrapper (root tool body)
  (let ((path (write-fixture root (format nil "tools/~A" tool)
                             (format nil "#!/bin/sh~%~A" body))))
    (uiop:run-program (list "chmod" "+x" path))))

#+(and sbcl unix)
(defun make-archive-fixtures (root)
  (let ((source (asdf:system-source-directory "rove"))
        (checkout (fixture-path root "checkout")))
    (tool-wrapper root "curl"
                  (format nil "exec '~A' --proto =file \"$@\"" (tool-executable "curl")))
    (uiop:run-program (list "mkdir" checkout))
    (uiop:run-program
     (append (list "cp" "-R")
             (loop for name in (directory-entry-names (namestring source))
                   unless (char= (char name 0) #\.)
                     collect (concatenate 'string (namestring source) name))
             (list checkout)))
    (dolist (release '("original" "updated"))
      (write-fixture root "checkout/release" release)
      (uiop:run-program
       (list "tar" "-czf" (fixture-path root (format nil "~A.tar.gz" release))
             "-C" (namestring root) "checkout")))
    (write-fixture root "invalid.tar.gz" "invalid archive")
    (write-fixture root "t.asd"
                   "(asdf:defsystem \"t\" :depends-on (\"rove\") :components ((:file \"sample\")))")
    (write-fixture root "sample.lisp"
                   "(defpackage #:installer-fixture (:use #:cl #:rove))
(in-package #:installer-fixture)
(deftest sample
  (ok (string= (uiop:getenv \"EXPECTED_RELEASE\")
               (first (uiop:read-file-lines
                       (merge-pathnames \"release\" (asdf:system-source-directory \"rove\")))))))")))

(defun check-installed-command (root bin release)
  (command-succeeds root (list (format nil "EXPECTED_RELEASE=~A" release)
                              (format nil "PATH=~Atools:~A" root (uiop:getenv "PATH")))
                    (fixture-path root (format nil "~A/rove" bin)) "t.asd"))

(defun restrict-to-portable-options (root)
  (dolist (entry '(("ln" "-s") ("mv" "-f" "-i") ("cp" "-R" "-p" "-P")
                   ("readlink" "-n") ("stat" "-f") ("mktemp" "-d")))
    (destructuring-bind (tool &rest options) entry
      (tool-wrapper root tool
                    (format nil "for arg do
  case \"$arg\" in
    --) break ;;
    ~{~A|~}-) ;;
    -*) printf 'Unsupported ~A option: %s\\n' \"$arg\" >&2; exit 1 ;;
  esac
done
exec '~A' \"$@\""
                            options tool (tool-executable tool))))))

#+(and sbcl unix)
(deftest checkout-install-is-repeatable
  (with-installer-fixture (root)
    (make-archive-fixtures root)
    (restrict-to-portable-options root)
    (let ((environment (archive-environment root "original"
                                            (format nil "ROVE_BIN_DIR=~Acommand dir" root)))
          (install (fixture-path root "checkout/scripts/install.sh"))
          (other-install (installer-script "scripts/install.sh")))
      (command-succeeds root environment "sh" install)
      (command-succeeds root environment "sh" install)
      (command-fails root environment "sh" other-install)
      (check-installed-command root "command dir" "updated"))))

#+(and sbcl unix)
(deftest portable-install-update-and-uninstall
  (with-installer-fixture (root)
    (make-archive-fixtures root)
    (restrict-to-portable-options root)
    (let* ((old-bin (format nil "ROVE_BIN_DIR=~Acommand dir" root))
           (original (archive-environment root "original" old-bin))
           (updated (archive-environment root "updated")))
      (when (install-archive root original)
        (check-installed-command root "command dir" "original")
        (install-archive root original)
        (command-succeeds root nil "rm" (fixture-path root "command dir/rove"))
        (when (install-archive root updated)
          (check-installed-command root "command dir" "updated")
          (when (install-archive root
                                 (archive-environment root "original"
                                                      (format nil "XDG_BIN_HOME=~Anew command dir" root)))
            (check-installed-command root "new command dir" "original")
            (ok (not (entry-metadata (fixture-path root "command dir"))))
            (write-fixture root "new command dir/user-file" "keep")
            (install-archive root (archive-environment root "updated"
                                                       (format nil "ROVE_BIN_DIR=~Alast bin" root)))
            (check-installed-command root "last bin" "updated")
            (ok (not (symbolic-link-p (fixture-path root "new command dir/rove"))))
            (ok (equal '("keep") (uiop:read-file-lines
                                  (fixture-path root "new command dir/user-file"))))
            (uninstall-archive root updated)
            (ok (not (entry-metadata (fixture-path root "last bin"))))
            (ok (not (entry-metadata (fixture-path root "install home"))))
            (uninstall-archive root updated)))))))

#+(and sbcl unix)
(deftest archive-install-with-missing-source
  (dolist (external '(nil t))
    (with-installer-fixture (root)
      (make-archive-fixtures root)
      (let* ((bin (cond (external "external bin") (t "install home/bin")))
             (settings (when external (list (format nil "ROVE_BIN_DIR=~A~A" root bin))))
             (original (apply #'archive-environment root "original" settings))
             (updated (archive-environment root "updated")))
        (when (install-archive root original)
          (command-succeeds root nil "rm" "-r" (fixture-path root "install home/source"))
          (when (install-archive root updated)
            (check-installed-command root bin "updated")
            (command-succeeds root nil "rm" "-r" (fixture-path root "install home/source"))
            (uninstall-archive root updated)
            (ok (not (symbolic-link-p (fixture-path root (format nil "~A/rove" bin)))))
            (ok (not (entry-metadata (fixture-path root "install home"))))))))))

#+(and sbcl unix)
(defun home-entries (root)
  (let ((entries nil))
    (labels ((visit (path)
               (push path entries)
               (when (sb-posix:s-isdir (sb-posix:stat-mode (sb-posix:lstat path)))
                 (dolist (name (directory-entry-names path))
                   (visit (concatenate 'string path "/" name))))))
      (visit (fixture-path root "install home")))
    (sort entries #'string<)))

#+(and sbcl unix)
(deftest failed-updates-preserve-the-installation
  (with-installer-fixture (root)
    (make-archive-fixtures root)
    (when (install-archive root (archive-environment root "original"))
      (write-fixture root "install home/user-file" "keep")
      (let ((before (home-entries root))
            (installer (installer-script "scripts/rove-installer.sh"))
            (new-bin (format nil "ROVE_BIN_DIR=~Ainstall home/new/bin" root)))
        (flet ((check-original ()
                 (ok (equal before (home-entries root)))
                 (check-installed-command root "install home/bin" "original")))
          (dolist (archive '("missing" "invalid"))
            (command-fails root (archive-environment root archive) "sh" installer)
            (check-original))
          (tool-wrapper root "ln" "printf 'link attempted\\n' > link-attempted
exit 1")
          (command-fails root (archive-environment root "updated" new-bin) "sh" installer)
          (ok (probe-file (fixture-path root "link-attempted")))
          (check-original)
          (tool-wrapper root "curl"
                        (format nil "'~A' --proto =file \"$@\" || exit
printf 'download started\\n' > download-started
kill -INT \"$INSTALLER_PID\"" (tool-executable "curl")))
          (command-fails root (archive-environment root "updated")
                         "sh" "-c" "export INSTALLER_PID=$$; exec sh \"$1\"" "sh" installer)
          (ok (probe-file (fixture-path root "download-started")))
          (check-original))))))

(defun make-command-conflict (root kind)
  (ecase kind
    (:file (write-fixture root "conflict bin/rove" "user command"))
    (:directory (write-fixture root "conflict bin/rove/user-file" "keep"))
    (:relative-link
     (write-fixture root "conflict bin/other" "relative target")
     (uiop:run-program (list "ln" "-s" "other" (fixture-path root "conflict bin/rove"))))
    (:dangling-link
     (uiop:run-program (list "ln" "-s" (fixture-path root "missing")
                             (fixture-path root "conflict bin/rove"))))))

#+(and sbcl unix)
(defun check-command-conflict (root kind)
  (let ((command (fixture-path root "conflict bin/rove")))
    (ecase kind
      (:file (ok (equal '("user command") (uiop:read-file-lines command))))
      (:directory (ok (equal '("keep") (uiop:read-file-lines
                                        (fixture-path root "conflict bin/rove/user-file")))))
      ((:relative-link :dangling-link)
       (ok (and (symbolic-link-p command)
                (string= (ecase kind
                           (:relative-link "other")
                           (:dangling-link (fixture-path root "missing")))
                         (sb-posix:readlink command))))))))

#+(and sbcl unix)
(deftest foreign-commands-are-preserved
  (dolist (kind '(:file :directory :relative-link :dangling-link))
    (with-installer-fixture (root)
      (make-archive-fixtures root)
      (let* ((bin (format nil "ROVE_BIN_DIR=~Aconflict bin" root))
             (environment (archive-environment root "original" bin))
             (installer (installer-script "scripts/rove-installer.sh"))
             (checkout (installer-script "scripts/install.sh")))
        (ensure-directories-exist (merge-pathnames "conflict bin/" root))
        (make-command-conflict root kind)
        (command-fails root environment "sh" checkout)
        (check-command-conflict root kind)
        (command-fails root environment "sh" installer)
        (check-command-conflict root kind)
        (command-succeeds root nil "rm" "-r" (fixture-path root "conflict bin/rove"))
        (when (install-archive root environment)
          (command-succeeds root nil "rm" (fixture-path root "conflict bin/rove"))
          (when (eq kind :relative-link)
            (command-succeeds root nil "rm" (fixture-path root "conflict bin/other")))
          (make-command-conflict root kind)
          (command-fails root (archive-environment root "updated") "sh" installer)
          (check-command-conflict root kind)
          (uninstall-archive root environment)
          (check-command-conflict root kind))))))

#+(and sbcl unix)
(deftest install-home-ownership
  (with-installer-fixture (root)
    (make-archive-fixtures root)
    (let ((original (archive-environment root "original"))
          (installer (installer-script "scripts/rove-installer.sh"))
          (home (fixture-path root "install home")))
      (command-succeeds root nil "mkdir" home)
      (let ((before (home-entries root)))
        (command-fails root original "sh" installer)
        (ok (equal before (home-entries root))))
      (write-fixture root "install home/user-file" "keep")
      (let ((before (home-entries root)))
        (command-fails root original "sh" installer)
        (ok (equal before (home-entries root))))
      (let ((real-home (fixture-path root "other home")))
        (command-succeeds root nil "mv" home real-home)
        (command-succeeds root nil "ln" "-s" real-home home)
        (command-fails root original "sh" installer)
        (ok (symbolic-link-p home))
        (ok (equal '("keep") (uiop:read-file-lines
                              (fixture-path root "other home/user-file")))))
      (command-succeeds root nil "rm" home)
      (when (install-archive root original)
        (write-fixture root "install home/user-file" "keep")
        (install-archive root (archive-environment root "updated"))
        (ok (equal '("keep") (uiop:read-file-lines
                              (fixture-path root "install home/user-file"))))
        (uninstall-archive root original)
        (ok (equal '("keep") (uiop:read-file-lines
                              (fixture-path root "install home/user-file"))))))))

#+(and sbcl unix)
(defun legacy-identity (path &key link)
  (let* ((metadata (sb-posix:lstat path))
         (device (sb-posix:stat-dev metadata))
         (inode (sb-posix:stat-ino metadata)))
    (cond (link
           (format nil "~D:~D:~D" device inode
                   (sb-posix:stat-size metadata)))
          (t (format nil "~D:~D" device inode)))))

#+(and sbcl unix)
(defun make-legacy-installation (root)
  (let ((home (fixture-path root "install home"))
        (bin (fixture-path root "legacy bin")))
    (uiop:run-program (list "mkdir" "-p" (fixture-path root "install home/source") bin))
    (uiop:run-program (list "tar" "-xzf" (fixture-path root "original.tar.gz")
                            "--strip-components=1" "-C" (fixture-path root "install home/source")))
    (uiop:run-program (list "ln" "-s" (fixture-path root "install home/source/bin/rove")
                            (fixture-path root "legacy bin/rove")))
    (write-fixture root "install home/.rove-install"
                   (format nil "~A~%~A~%~A~%~A~%~A" home (legacy-identity home)
                           bin (legacy-identity (fixture-path root "legacy bin/rove") :link t)
                           (legacy-identity bin)))))

#+(and sbcl unix)
(deftest legacy-records-support-update-and-removal
  (dolist (update '(nil t))
    (with-installer-fixture (root)
      (make-archive-fixtures root)
      (make-legacy-installation root)
      (let ((updated (archive-environment root "updated")))
        (when update
          (install-archive root updated)
          (check-installed-command root "legacy bin" "updated"))
        (uninstall-archive root updated)
        (ok (not (entry-metadata (fixture-path root "legacy bin"))))
        (ok (not (entry-metadata (fixture-path root "install home"))))))))
