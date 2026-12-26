(defpackage #:rove/core/suite/file
  (:use #:cl)
  (:export #:resolve-file
           #:system-files
           #:component-source-files
           #:aggregate-system-p
           #:package-inferred-system-component-names
           #:system-hook-components
           #:source-file-packages
           #:system-load-force
           #:*snapshot-compile-outputs*
           #:load-system-for-snapshot-update
           #:invalidate-snapshot-compile-outputs
           #:file-package
           #:record-file-test-package
           #:inferred-system-packages))
(in-package #:rove/core/suite/file)

(defun compile-file-p (pathname)
  (check-type pathname pathname)
  (equal (pathname-type pathname)
         (uiop:compile-file-type)))

(defun multithread-suffix-p (impl)
  (and (stringp impl)
       (<= 2 (length impl))
       (string= impl "-s" :start1 (- (length impl) 2))))

;; Rate-limit the ASDF probe error warning so a permanently broken
;; ASDF configuration does not flood *error-output* with one warning
;; per compiled file.  Reset on image restore so a corrected image
;; produces the warning again if the probe subsequently fails.
(defvar *translation-probe-warned* nil)
(uiop:register-image-restore-hook
  (lambda () (setf *translation-probe-warned* nil)) t)

(defun effective-fasl-cache-root ()
  "Return the root directory under which ASDF stores compiled files
according to the current output translation configuration.
When ASDF_OUTPUT_TRANSLATIONS points to a custom cache, this returns that
custom root rather than the default asdf:*user-cache*.
Returns nil if the translation appears to be an identity (no separate cache)
or if the ASDF probe signals an error.

The probe pathname is intentionally one directory component deep so that
butlast peeling exactly (length source-comps) components isolates the prefix.
This assumes a single uniform translation rule applies to all source files.

Not memoized: called once per compiled file during load, and ASDF output
translations may be reconfigured during an interactive session."
  (handler-case
      (let* ((probe (make-pathname :directory '(:absolute "rove--fasl-probe")
                                   :name "probe" :type "lisp"))
             (translated (asdf:apply-output-translations probe))
             (source-comps (cdr (pathname-directory probe)))
             (trans-comps (cdr (pathname-directory translated)))
             (cache-comps (butlast trans-comps (length source-comps))))
        (when (and cache-comps (every #'stringp cache-comps))
          (make-pathname :directory (cons :absolute cache-comps)
                         :name nil :type nil :version nil
                         :defaults translated)))
    (error (e)
      (unless *translation-probe-warned*
        (setf *translation-probe-warned* t)
        (warn "effective-fasl-cache-root: ASDF output translation probe failed: ~A. ~
               Falling back to asdf:*user-cache*."
              e))
      nil)))

(defun resolve-file (pathname)
  (block nil
    (unless pathname
      (return nil))
    (let ((pathname (uiop:ensure-absolute-pathname pathname)))
      (unless (compile-file-p pathname)
        (return pathname))
      ;; Determine the actual cache root: prefer the dynamically probed root
      ;; (which honours ASDF_OUTPUT_TRANSLATIONS) over *user-cache*.
      (let* ((cache-root (or (effective-fasl-cache-root)
                             asdf:*user-cache*)))
        (unless cache-root
          (return pathname))
        (let* ((fasl-str (namestring pathname))
               (impl (uiop:implementation-identifier))
               (multithread-root
                 ;; UIOP may add a -s suffix for multithreaded SBCL.  Some FASLs
                 ;; were compiled under the suffix-less variant of the cache dir.
                 ;; Use cache-root (not *user-cache*) as the base so that custom
                 ;; ASDF_OUTPUT_TRANSLATIONS are respected here too.
                 (when (and (uiop:featurep :sb-thread)
                            (multithread-suffix-p impl))
                   (merge-pathnames
                    (subseq impl 0 (- (length impl) 2))
                    (uiop:pathname-parent-directory-pathname cache-root))))
               (match-root
                 (cond
                   ((eql (search (namestring cache-root) fasl-str) 0)
                    cache-root)
                   ((and multithread-root
                         (eql (search (namestring multithread-root) fasl-str) 0))
                    multithread-root))))
          (if match-root
              (let* ((directories (nthcdr (length (pathname-directory match-root))
                                          (pathname-directory pathname)))
                     (device (pathname-device pathname))
                     (device (when (and device (not (eq device :unspecific)))
                               (pop directories))))
                (if (or device directories)
                    (make-pathname
                     :type "lisp"
                     :defaults pathname
                     :device device
                     :directory (cons :absolute directories))
                    (uiop:lispize-pathname pathname)))
              (uiop:lispize-pathname pathname)))))))


(defun system-component-p (system-name component-name strict-prefix-p)
  (and (< (length system-name) (length component-name))
       (or (not strict-prefix-p)
           (char= #\/ (char component-name (length system-name))))
       (string= system-name
                component-name
                :end2 (length system-name))))

(defun component-source-files (component)
  (typecase component
    (asdf:cl-source-file (list component))
    ((or asdf:module
         asdf:system)
     (mapcan #'component-source-files
             (copy-seq (asdf:component-children component))))))

(defun dependency-name (spec)
  "The system name a :depends-on entry names, or NIL."
  (if (consp spec)
      (case (first spec)
        (:version (dependency-name (second spec)))
        (:feature (when (uiop:featurep (second spec))
                    (dependency-name (third spec)))))
      (asdf:coerce-name spec)))

(defun aggregate-system-p (system)
  "True for a package-inferred system without a source file of its own."
  (and (typep system 'asdf:package-inferred-system)
       (null (component-source-files system))))

(defun package-inferred-system-component-names (system-designator &optional strict-prefix-p)
  "The names of the dependencies of a system whose files belong to it: those
under its name and, for an aggregate, those it lists in its primary system."
  (let ((system (asdf:find-system system-designator)))
    (let* ((already-seen (make-hash-table :test 'equal))
           (deps (loop for spec in (asdf:component-sideway-dependencies system)
                       for name = (dependency-name spec)
                       when name collect (string-downcase name)))
           (system-name (asdf:component-name system))
           (primary-prefix (when (aggregate-system-p system)
                             (format nil "~A/" (asdf:primary-system-name system)))))
      (let ((system-component-names
              (remove-if-not (lambda (name)
                               (and (not (gethash name already-seen))
                                    (or (system-component-p system-name name strict-prefix-p)
                                        (and primary-prefix
                                             (uiop:string-prefix-p primary-prefix name)))))
                             deps)))
        (dolist (comp system-component-names)
          (setf (gethash comp already-seen) t))
        (append (mapcan (lambda (name)
                          (package-inferred-system-component-names name strict-prefix-p))
                        system-component-names)
                system-component-names)))))

(defun package-inferred-system-files (system strict-prefix-p)
  (remove-duplicates
   (mapcan (lambda (name)
             (component-source-files (asdf:find-system name)))
           (package-inferred-system-component-names system strict-prefix-p))
   :from-end t))

(defun system-load-force (system-designator)
  (let* ((system (asdf:find-system system-designator))
         (name (asdf:component-name system)))
    (if (typep system 'asdf:package-inferred-system)
        (cons name
              (remove-duplicates
               (package-inferred-system-component-names system t)
               :test #'equal :from-end t))
        t)))

(defvar *snapshot-compile-outputs* nil)

(defun remember-snapshot-compile-outputs (system)
  (let ((operation (asdf:make-operation 'asdf:compile-op)))
    (dolist (component (component-source-files system))
      (let ((source (probe-file (asdf:component-pathname component))))
        (when source
          (dolist (output (asdf:output-files operation component))
            (pushnew output (gethash source *snapshot-compile-outputs*) :test #'equal)))))))

(defun call-with-fresh-asdf-cache (thunk &key override-forcing)
  (let ((session-package (find-package :asdf/session)))
    (if session-package
        (uiop:symbol-call session-package :call-with-asdf-session thunk
                          :override t :override-cache t :override-forcing override-forcing)
        (uiop:symbol-call :asdf/cache :call-with-asdf-cache thunk :override t))))

(defun load-system-for-snapshot-update (system)
  (let ((force (system-load-force system)))
    (call-with-fresh-asdf-cache
     (lambda ()
       (asdf:load-system system :force force)
       (when *snapshot-compile-outputs*
         (dolist (target (if (eq force t) (list system) force))
           (remember-snapshot-compile-outputs (asdf:find-system target)))))
     :override-forcing t)))

(defun invalidate-snapshot-compile-outputs (source)
  (when *snapshot-compile-outputs*
    (dolist (output (gethash source *snapshot-compile-outputs*))
      (when (probe-file output)
        (delete-file output)))))

(defun system-source-files (system &optional strict-prefix-p)
  "The CL-SOURCE-FILE components of SYSTEM, or of its subsystems if it is a
package-inferred system."
  (etypecase system
    (asdf:package-inferred-system
     (package-inferred-system-files system strict-prefix-p))
    (asdf:system (component-source-files system))))

(defun system-files (system)
  (mapcar #'asdf:component-pathname (system-source-files system)))

(defun system-hook-components (system)
  (if (typep system 'asdf:package-inferred-system)
      (let ((name (asdf:component-name system))
            (listed (package-inferred-system-component-names system t)))
        (remove-if-not
         (lambda (component)
           (and (typep component 'asdf:cl-source-file)
                (let ((owner (asdf:component-system component)))
                  (or (eq owner system)
                      (system-component-p name (asdf:component-name owner) t)
                      (member (asdf:component-name owner) listed :test #'equal)))))
         (asdf:required-components system :other-systems t)))
      (component-source-files system)))

(defun matching-source-components (path system)
  (let ((components (component-source-files system)))
    (when (typep system 'asdf:package-inferred-system)
      (setf components (append components (system-source-files system))))
    (remove-if-not (lambda (component)
                     (equal path (probe-file (asdf:component-pathname component))))
                   components)))

(defun unique-source-component (path components)
  (let ((components (remove-duplicates components)))
    (when (cdr components)
      (error "Multiple systems contain ~A: ~{~A~^, ~}."
             path (mapcar (lambda (component)
                            (asdf:component-name (asdf:component-system component)))
                          components)))
    (first components)))

(defun system-source-component (path system)
  (unique-source-component path (matching-source-components path system)))

(defun project-source-component (path definition)
  (unique-source-component
   path
   (loop for name in (asdf:registered-systems)
         for system = (asdf:registered-system name)
         for source = (asdf:system-source-file system)
         when (and source (equal definition (probe-file source)))
           append (matching-source-components path system))))

(defun file-defpackage (path)
  (with-standard-io-syntax
    (let ((*read-eval* nil))
      (handler-case
          (asdf/package-inferred-system::file-defpackage-form path)
        (reader-error () nil)
        (package-error () nil)))))

(defun file-package-dependencies (path)
  (let ((form (file-defpackage path)))
    (when form
      (asdf/package-inferred-system::package-dependencies
       (list* (first form) (second form)
              (remove-if-not
               (lambda (option)
                 (member (first option)
                         '(:use :mix :reexport :use-reexport :mix-reexport
                           :import-from :shadowing-import-from)))
               (cddr form)))))))

(defun load-inferred-file-dependencies (path system)
  (when (and (typep system 'asdf:package-inferred-system)
             (uiop:subpathp (truename path) (asdf:system-source-directory system)))
    (let ((inferred-p nil))
      (dolist (package (file-package-dependencies path))
        (let ((dependency (asdf/package-inferred-system::package-name-system package)))
          (when (and (stringp dependency)
                     (equal (asdf:primary-system-name dependency)
                            (asdf:component-name system)))
            (cond ((find-package package)
                   (when (asdf:registered-system dependency)
                     (setf inferred-p t)))
                  ((asdf:find-system dependency nil)
                   (asdf:load-system dependency)
                   (setf inferred-p t))))))
      inferred-p)))

(defvar *file-package*
  (make-hash-table :test 'equal))

(defstruct file-registration
  first-suite-package
  test-packages)

(defun file-registration (file)
  (let* ((key (uiop:native-namestring file))
         (entry (gethash key *file-package*)))
    (etypecase entry
      ((or null file-registration) entry)
      (package
       (setf (gethash key *file-package*)
             (make-file-registration :first-suite-package entry))))))

(defun ensure-file-registration (file)
  (or (file-registration file)
      (setf (gethash (uiop:native-namestring file) *file-package*)
            (make-file-registration))))

(defun file-package (file &optional (warn t))
  (let* ((registration (file-registration file))
         (package (and registration (file-registration-first-suite-package registration))))
    (when (and (null package) warn)
      (warn "No package found for file '~A'." file))
    package))

(defun (setf file-package) (package file)
  (setf (file-registration-first-suite-package (ensure-file-registration file)) package))

(defun record-file-test-package (file package)
  (let* ((registration (ensure-file-registration file))
         (packages (file-registration-test-packages registration)))
    (unless (member package packages)
      (setf (file-registration-test-packages registration)
            (append packages (list package))))))

(defun file-test-packages (file)
  (let ((registration (file-registration file)))
    (when registration
      (file-registration-test-packages registration))))

(defun source-file-packages (component)
  (let* ((source (asdf:component-pathname component))
         (outputs (asdf:output-files (asdf:make-operation 'asdf:compile-op) component))
         (test-packages
           (remove-duplicates
            (mapcan (lambda (file) (copy-list (file-test-packages file)))
                    (cons source outputs))
            :from-end t)))
    (if (cdr test-packages)
        test-packages
        (let ((package (or (file-package source nil)
                           (some (lambda (output)
                                   (file-package (uiop:lispize-pathname output) nil))
                                 outputs))))
          (ordered-packages (list (when package (list package))
                                  test-packages))))))

(defun ordered-packages (package-groups)
  (remove-duplicates (loop for group in package-groups append group) :from-end t))

(defun system-packages (system)
  (ordered-packages (mapcar #'source-file-packages (system-source-files system))))

(defun inferred-system-packages (system &optional strict-prefix-p)
  (let* ((dependencies (mapcar #'source-file-packages
                               (system-source-files system strict-prefix-p)))
         (own-groups (remove-if-not #'cdr
                                    (mapcar #'source-file-packages
                                            (component-source-files system))))
         (groups (append dependencies own-groups))
         (packages (ordered-packages groups))
         (named-package (find-package (string-upcase (asdf:component-name system)))))
    (cond ((and named-package
                (notany (lambda (group)
                          (and (cdr group) (member named-package group)))
                        groups))
           (append packages (list named-package)))
          (t packages))))
