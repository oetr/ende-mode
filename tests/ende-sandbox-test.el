;;; ende-sandbox-test.el --- Podman sandbox tests -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;;
;; Author: Peter Samarin <peter.samarin@gmail.com>
;; Maintainer: Peter Samarin <peter.samarin@gmail.com>
;; Keywords: lisp, tools
;; URL: https://github.com/oetr/ende-mode
;; SPDX-License-Identifier: AGPL-3.0-only

;; This file is part of Ende.

;; Ende is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as published
;; by the Free Software Foundation, version 3 of the License.
;;
;; Ende is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU Affero General Public License for more details.
;;
;; You should have received a copy of the GNU Affero General Public License
;; along with Ende.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Behavior tests for authorization, persistence, and lifecycle boundaries.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'ende)
(require 'ende-test-helpers)
(require 'ende-chat-test-helpers)

(defconst ende-test--sandbox-pin
  (concat "registry.example/ende-test@sha256:" (make-string 64 ?a)))

(defvar ende-test--sandbox-owner 700000)
(defvar ende-test--sandbox-image-cache :unset)

(defun ende-test--sandbox-config-forms (root forms &optional image)
  "Resolve a sandbox-enabled chat policy for ROOT and data FORMS."
  (with-temp-buffer
    (org-mode)
    (insert (format "#+begin_ende\n(root %S)\n" root))
    (when image
      (insert (format "(podman-image %S)\n" image)))
    (dolist (form forms)
      (insert (format "%S\n" form)))
    (insert "#+end_ende\n\n* Sandbox\n")
    (let* ((document (ende-chat--build-document))
           (job (car (ende-chat--document-headlines document))))
      (ende-chat-config-resolve
       (ende-chat--document-tree document)
       (ende-chat--document-parent document) job))))

(defun ende-test--sandbox-config (root &optional image &rest forms)
  "Resolve a sandbox policy for ROOT with IMAGE and additional FORMS."
  (ende-test--sandbox-config-forms
   root
   `((resource project (include "**") (exclude "private/**"))
     (resource output (include "out/**"))
     (tools run_sandbox_command copy_from_sandbox list_project_files
            edit_file create_file delete_file)
     (set-tool-resources run_sandbox_command list_project_files edit_file
                         create_file delete_file :resources project)
     (set-tool-resources copy_from_sandbox :resources output)
     ,@forms)
   image))

(defun ende-test--sandbox-workspace (sandbox relative)
  "Return RELATIVE path in SANDBOX's workspace."
  (expand-file-name relative (ende-sandbox-workspace sandbox)))

(defun ende-test--sandbox-fixture (owner root files)
  "Register a workspace snapshot for OWNER from FILES under ROOT."
  (let* ((base (make-temp-file "ende-sandbox-fixture-" t))
         (workspace (expand-file-name "workspace" base))
         (sandbox nil))
    (make-directory workspace)
    (dolist (source files)
      (let* ((relative (file-relative-name source root))
             (destination (expand-file-name relative workspace)))
        (make-directory (file-name-directory destination) t)
        (copy-file source destination)))
    (setq sandbox
          (ende-sandbox--create :owner owner :root root :base base
                                :workspace workspace))
    (puthash owner sandbox ende-sandbox--by-owner)
    sandbox))

(defun ende-test--sandbox-create (owner root image files)
  "Create OWNER's snapshot from FILES and await its worker."
  (let ((sandbox (ende-sandbox-create owner root image nil))
        (done nil)
        (failure nil))
    (ende-sandbox-with-quiesced-workspace
     sandbox
     (lambda (operation callback)
       (ende-sandbox--run-worker
        operation 'ende-snapshot #'ende-snapshot-prepare
        (list (ende-sandbox-store owner root) root files (ende-sandbox-workspace sandbox)) nil callback))
     (lambda (_value error) (setq done t failure error)))
    (ende-test--wait-for (lambda () done))
    (should-not failure)
    sandbox))

(defun ende-test--sandbox-workspace-ready-p ()
  "Return non-nil when rootless Podman can create a tmpfs workspace here."
  (and (not (zerop (user-uid)))
       (executable-find "podman")
       (file-directory-p "/dev/shm")
       (file-writable-p "/dev/shm")
       (ende-sandbox--tmpfs-p (file-truename "/dev/shm"))))

(defun ende-test--sandbox-call (name arguments root configuration owner)
  "Call tool NAME and wait for its async or synchronous result."
  (let* ((done nil)
         (result nil)
         (cancel nil)
         (ende-tools--execution-owner owner)
         (ende-tools--register-cancellation-function
          (lambda (function) (setq cancel function))))
    (unwind-protect
        (progn
          (ende-tool-call-async
           name arguments root configuration
           (lambda (value) (setq result value done t)))
          (ende-test--wait-for (lambda () done) :timeout 150.0
                               :description (format "sandbox tool %s" name))
          result)
      (when cancel (funcall cancel)))))

(defun ende-test--sandbox-run (arguments root configuration owner)
  "Run command ARGUMENTS for OWNER and return its structured result."
  (let ((call (ende-test--sandbox-call
               "run_sandbox_command" arguments root configuration owner)))
    (should (plist-get call :ok))
    (plist-get call :result)))

(defun ende-test--sandbox-command-stderr (stderr)
  "Return command STDERR after any structured Podman diagnostic lines."
  (let ((diagnostics-end
         (if (string-match
              (concat
               "\\`\\(?:time=\"[^\"]+\" level=[[:alpha:]]+ "
               "msg=\"[^\n]*\"\n\\)*")
              stderr)
             (match-end 0)
           0)))
    (substring stderr diagnostics-end)))

(defun ende-test--sandbox-image-available-p (image)
  "Return non-nil if IMAGE is already available to local rootless Podman."
  (and (executable-find "podman")
       (not (zerop (user-uid)))
       (with-temp-buffer
         (and (zerop (call-process "podman" nil t nil "image" "exists" image))
              (zerop (call-process
                      "podman" nil t nil "info" "--format"
                      "{{.Host.Security.Rootless}}"))
              (string-match-p "true" (buffer-string))))))

(defun ende-test--sandbox-image ()
  "Return a locally installed digest-pinned image suitable for testing."
  (if (not (eq ende-test--sandbox-image-cache :unset))
      ende-test--sandbox-image-cache
    (setq ende-test--sandbox-image-cache
          (let ((configured (getenv "ENDE_PODMAN_TEST_IMAGE")))
            (cond
             ((and configured
                   (string-match-p
                    "\\`[[:graph:]]+@sha256:[[:xdigit:]]\\{64\\}\\'"
                    configured)
                   (ende-test--sandbox-image-available-p configured))
              configured)
             ((not (executable-find "podman")) nil)
             (t
              (with-temp-buffer
                (when (zerop
                       (call-process
                        "podman" nil t nil "images" "--format"
                        "{{.Repository}}@{{.Digest}}"))
                  (let ((images (split-string (buffer-string) "\n" t)))
                    (or (cl-find-if
                         (lambda (image)
                           (and (string-prefix-p "localhost/ende-dev@" image)
                                (ende-test--sandbox-image-available-p image)))
                         images)
                        (cl-find-if
                         (lambda (image)
                           (and (string-prefix-p
                                 "docker.io/library/alpine@" image)
                                (ende-test--sandbox-image-available-p image)))
                         images)
                        (cl-find-if
                         (lambda (image)
                           (and (not (string-prefix-p "<none>@" image))
                                (string-match-p
                                 "@sha256:[[:xdigit:]]\\{64\\}\\'" image)
                                (ende-test--sandbox-image-available-p image)))
                         images)))))))))))

(defun ende-test--sandbox-make-project (root)
  "Create a small project tree under ROOT."
  (make-directory (expand-file-name "public" root) t)
  (make-directory (expand-file-name "private" root) t)
  (make-directory (expand-file-name "out" root) t)
  (with-temp-file (expand-file-name "public/main.c" root)
    (insert "int main(void) { return 23; }\n"))
  (with-temp-file (expand-file-name "public/second.txt" root)
    (insert "another authorized file\n"))
  (with-temp-file (expand-file-name "private/secret.txt" root)
    (insert "not authorized\n"))
  (with-temp-file (expand-file-name ".env" root)
    (insert "TOKEN=never copied\n")))

(defun ende-test--sandbox-wait-clean (owners)
  "Wait until OWNER sandboxes have completed asynchronous cleanup."
  (ende-test--wait-for
   (lambda ()
     (and (not (cl-some #'ende-sandbox-for-owner owners))
          (not (cl-some (lambda (sandbox)
                          (memq (ende-sandbox-owner sandbox) owners))
                        ende-sandbox--retired))))
   :timeout 60.0 :description "sandbox owner cleanup")
  (should-not (cl-some #'ende-sandbox-for-owner owners)))

(defun ende-test--sandbox-cleanup-owner (owner)
  "Clean OWNER's sandbox and await all retired workspace deletion."
  (ende-sandbox-cleanup-owner owner)
  (ende-test--sandbox-wait-clean (list owner)))

(defun ende-test--collaboration-config (root &rest tools)
  "Resolve sandbox TOOLS with narrower collaboration grants under ROOT."
  (ende-test--sandbox-config-forms
   root `((resource project (include "**") (exclude "secret/*"))
          (resource share (include "src/*"))
          (tools run_sandbox_command edit_file ,@tools)
          (set-tool-resources run_sandbox_command edit_file :resources project)
          (set-tool-resources ,@tools :resources share))
   ende-test--sandbox-pin))

(defun ende-test--collaboration-start (owner root config)
  "Prepare OWNER's workspace in a real worker using ROOT and CONFIG."
  (cl-letf (((symbol-function 'ende-sandbox-create)
             (lambda (id directory _image _args) (ende-test--sandbox-fixture id directory nil)))
            ((symbol-function 'ende-sandbox--ensure-container)
             (lambda (_sandbox _command _cwd _timeout done)
               (funcall done (ende-sandbox--result 0 "" "" nil nil) nil))))
    (ende-test--sandbox-run '(:command "true") root config owner))
  (ende-sandbox-workspace (ende-sandbox-for-owner owner)))

(ert-deftest ende-test/sandbox-refresh-and-publish ()
  (let* ((root (make-temp-file "ende-refresh-" t))
         (parent (cl-incf ende-test--sandbox-owner)) (owner (cl-incf ende-test--sandbox-owner))
         (config (ende-test--collaboration-config root 'refresh_sandbox 'publish_changes))
         (family (ende--make-job-family :root (ende--make-job :id parent)))
         (child (ende--make-job :id owner :family family))
         (store nil))
    (unwind-protect
        (cl-letf (((symbol-function 'ende-queue-live-job-by-id) (lambda (id) (and (= owner id) child))))
          (make-directory (expand-file-name "src" root))
          (dolist (name '("src/a" "src/b" "src/c" "src/d" "src/e" "other"))
            (with-temp-file (expand-file-name name root) (insert "original")))
          (let* ((work (ende-test--collaboration-start owner root config))
                 (a (expand-file-name "src/a" work))
                 (local (expand-file-name "src/new" work))
                 (artifact (expand-file-name "out" work))
                 (args '(:paths ["src/new" "src/a" "src/d" "src/e" "src/b" "src/a"])))
            (setq store (ende-sandbox-store parent root))
            (should (equal store (car (ende-snapshot-baseline work))))
            (with-temp-file a (insert "worker"))
            (with-temp-file artifact (insert "build"))
            (with-temp-file local (insert "new"))
            (set-file-modes local #o750)
            (delete-file (expand-file-name "src/d" work))
            (dolist (name '("src/a" "src/b" "src/added" "other"))
              (with-temp-file (expand-file-name name root) (insert "host")))
            (delete-file (expand-file-name "src/c" root))
            (let* ((reply (ende-test--sandbox-call 'refresh_sandbox '(:paths ["."]) root config owner))
                   (result (plist-get reply :result)))
              (should (plist-get reply :ok))
              (should (equal (plist-get result :added) ["src/added"]))
              (should (equal (plist-get result :modified) ["src/b"]))
              (should (equal (plist-get result :deleted) ["src/c"]))
              (should (equal (plist-get (aref (plist-get result :conflicts) 0) :path) "src/a")))
            (should (equal (ende-snapshot--bytes (expand-file-name "other" work)) "original"))
            (should (equal (ende-snapshot--bytes a) "worker"))
            (should (equal (ende-snapshot--bytes artifact) "build"))
            (should-not (file-exists-p (expand-file-name "src/c" work)))
            (should (plist-get (ende-test--sandbox-call
                                'edit_file '(:path "src/e" :edits [(:anchor "original" :position "replace" :text "sync")])
                                root config owner) :ok))
            (dolist (bad '("other" "../src/a"))
              (should-not (plist-get (ende-test--sandbox-call 'publish_changes (list :paths (vector bad))
                                                              root config owner) :ok)))
            (let* ((reply (ende-test--sandbox-call 'publish_changes args root config owner))
                   (result (plist-get reply :result)) (id (plist-get result :changeset)))
              (should (plist-get reply :ok))
              (should (equal (plist-get result :added) ["src/new"]))
              (should (equal (plist-get result :modified) ["src/a"]))
              (should (equal (plist-get result :deleted) ["src/d"]))
              (with-temp-file a (insert "later"))
              (ende-test--sandbox-cleanup-owner owner)
              (let ((delta (cdr (ende-snapshot-load store "cs" id))))
                (should (equal (cdr (ende-snapshot-value store (nth 1 (assoc "src/a" delta)))) "original"))
                (should (equal (cdr (ende-snapshot-value store (nth 2 (assoc "src/a" delta)))) "worker"))
                (should (= (car (nth 2 (assoc "src/new" delta))) #o750))
                (should-not (nth 2 (assoc "src/d" delta)))))))
      (ende-test--sandbox-cleanup-owner owner)
      (ende-test--sandbox-cleanup-owner parent)
      (delete-directory root t))
    (ende-test--wait-for (lambda () (not (file-exists-p store))) :timeout 10)))

(ert-deftest ende-test/sandbox-merge-atomic-and-scoped ()
  (let* ((root (make-temp-file "ende-compose-" t))
         (owner (cl-incf ende-test--sandbox-owner))
         (config (ende-test--collaboration-config root 'merge_changes))
         (host (expand-file-name "src/a" root)))
    (unwind-protect
        (progn
          (make-directory (file-name-directory host))
          (with-temp-file host (insert "a\nb\nc\n"))
          (let* ((work (ende-test--collaboration-start owner root config))
                 (a (expand-file-name "src/a" work)) (b (expand-file-name "src/b" work))
                 (base (ende-snapshot-baseline work)) (store (car base))
                 (old (gethash "src/a" (ende-snapshot-table store (cdr base)))))
            (cl-labels ((publish (path from text)
                          (ende-snapshot-save store "cs"
                                              (list (cdr base) (list path from (ende-snapshot--freeze
                                                                                store (cons #o644 text))))))
                        (merge-ids (&rest ids)
                          (ende-test--sandbox-call 'merge_changes (list :changesets (vconcat ids))
                                                   root config owner)))
              (let ((first (publish "src/a" old "A\nb\nc\n"))
                    (second (publish "src/b" nil "added")))
                (with-temp-file a (insert "local\nb\nc\n"))
                (should-not (plist-get (merge-ids (publish "other" nil "out")) :ok))
                (let* ((reply (merge-ids first second))
                       (conflict (aref (plist-get (plist-get reply :result) :conflicts) 0)))
                  (should (equal (plist-get conflict :path) "src/a"))
                  (should (equal (plist-get conflict :current) "local\n"))
                  (should (equal (plist-get conflict :base) "a\n"))
                  (should (equal (plist-get conflict :proposed) "A\n")))
                (should-not (file-exists-p b))
                (should (equal (ende-snapshot--bytes a) "local\nb\nc\n"))
                (with-temp-file a (insert "a\nb\nC\n"))
                (should (plist-get (merge-ids second first first) :ok))
                (should (equal (ende-snapshot--bytes a) "A\nb\nC\n"))
                (should (equal (ende-snapshot--bytes b) "added"))
                (should (equal (ende-snapshot--bytes host) "a\nb\nc\n"))
                (should (equal base (ende-snapshot-baseline work)))))))
      (ende-test--sandbox-cleanup-owner owner)
      (delete-directory root t))))

(ert-deftest ende-test/sandbox-composed-podman-command ()
  :tags '(integration)
  (let* ((image (or (ende-test--sandbox-image) (ert-skip "Need a local rootless Podman image")))
         (root (make-temp-file "ende-composed-" t))
         (host (expand-file-name "src/a" root))
         (parent (cl-incf ende-test--sandbox-owner)) (child (cl-incf ende-test--sandbox-owner))
         (family (ende--make-job-family :root (ende--make-job :id parent)))
         (job (ende--make-job :id child :family family))
         (config (plist-put (ende-test--collaboration-config root 'publish_changes 'accept_changes)
                            :podman-image image)))
    (unwind-protect
        (cl-letf (((symbol-function 'ende-queue-live-job-by-id)
                   (lambda (id) (if (= id child) job (ende-job-family-root family)))))
          (setf (ende-job-family (ende-job-family-root family)) family)
          (make-directory (file-name-directory host))
          (with-temp-file host (insert "first\nmiddle\nlast\n"))
          (ende-test--sandbox-run '(:command "printf 'FIRST\\nmiddle\\nlast\\n' > src/a") root config child)
          (let* ((reply (ende-test--sandbox-call 'publish_changes '(:paths ["src/a"]) root config child))
                 (id (plist-get (plist-get reply :result) :changeset)))
            (should id)
            (ende-test--sandbox-cleanup-owner child)
            (ende-test--sandbox-run '(:command "printf 'first\\nmiddle\\nLAST\\n' > src/a; printf new > src/new")
                                    root config parent)
            (let* ((persistent (ende-sandbox-for-owner parent))
                   (result (ende-test--sandbox-run '(:command "cat a new; echo polluted > a; touch built"
                                                     :cwd "src" :changesets "published" :include_local_changes t)
                                                   root config parent))
                   (store (ende-sandbox-store parent root))
                   (record (ende-snapshot-load store "candidate" (plist-get result :snapshot)))
                   (tree (ende-snapshot-table store (plist-get record :tree))))
              (should (plist-get record :passed))
              (should (equal (plist-get result :changesets) (vector id)))
              (should (equal (plist-get record :base) (plist-get result :base)))
              (should (equal (plist-get result :stdout) "FIRST\nmiddle\nLAST\nnew"))
              (should (equal (cdr (ende-snapshot-value store (gethash "src/a" tree))) "FIRST\nmiddle\nLAST\n"))
              (should-not (gethash "src/built" tree))
              (should (eq persistent (ende-sandbox-for-owner parent)))
              (should (equal (ende-snapshot--bytes host) "first\nmiddle\nlast\n"))
              (should (equal (plist-get (ende-test--sandbox-run '(:command "cat src/a") root config parent) :stdout)
                             "first\nmiddle\nLAST\n"))
              (let ((failed (ende-test--sandbox-run (list :command "cat src/a; exit 7" :changesets (vector id))
                                                    root config parent)))
                (should (equal (plist-get failed :stdout) "FIRST\nmiddle\nlast\n"))
                (should (= (plist-get failed :exit_code) 7))
                (should-not (plist-get (ende-snapshot-load store "candidate" (plist-get failed :snapshot)) :passed))
                (should-not (plist-get (ende-test--sandbox-call
                                        'accept_changes (list :snapshot (plist-get failed :snapshot)
                                                              :expected_base (plist-get failed :base))
                                        root config parent) :ok)))
              (let ((accepted (ende-test--sandbox-call
                               'accept_changes (list :snapshot (plist-get result :snapshot)
                                                     :expected_base (plist-get result :base))
                               root config parent)))
                (should (plist-get accepted :ok))
                (should (= (length (plist-get (plist-get accepted :result) :files)) 2))
                (should (equal (ende-snapshot--bytes host) "FIRST\nmiddle\nLAST\n"))
                (should (equal (ende-snapshot--bytes (expand-file-name "src/new" root)) "new"))
                (should-not (file-exists-p (expand-file-name "src/built" root)))
                (should (equal (ende-snapshot--bytes (ende-test--sandbox-workspace persistent "src/a"))
                               (ende-snapshot--bytes host))))
              (should-not (cl-find parent ende-sandbox--temporary :key #'ende-sandbox-owner)))))
      (ende-test--sandbox-cleanup-owner child)
      (ende-test--sandbox-cleanup-owner parent)
      (delete-directory root t))))

(ert-deftest ende-test/sandbox-accept-revalidates-and-rolls-back ()
  (let* ((root (make-temp-file "ende-promote-" t)) (owner (cl-incf ende-test--sandbox-owner))
         (child (cl-incf ende-test--sandbox-owner)) (other (cl-incf ende-test--sandbox-owner))
         (parent (ende--make-job :id owner :state 'running))
         (family (ende--make-job-family :root parent))
         (ende--retained-jobs (make-hash-table :test #'eql))
         (config (ende-test--collaboration-config root 'accept_changes))
         (a (expand-file-name "src/a" root)) (b (expand-file-name "src/b" root))
         (c (expand-file-name "src/c" root)) (dependency (expand-file-name "other" root))
         (binary (unibyte-string 0 255 13 10)))
    (setf (ende-job-family parent) family)
    (puthash owner parent ende--retained-jobs)
    (puthash child (ende--make-job :id child :state 'running :family family :parent parent) ende--retained-jobs)
    (let ((job (ende--make-job :id other :state 'running)))
      (setf (ende-job-family job) (ende--make-job-family :root job))
      (puthash other job ende--retained-jobs))
    (unwind-protect
        (progn
          (make-directory (file-name-directory a))
          (ende-file-write-new a "old" nil #o640)
          (ende-file-write-new c "delete" nil #o644)
          (ende-file-write-new dependency "dependency" nil #o644)
          (let* ((store (ende-sandbox-store owner root))
                 (table (ende-snapshot-index store root (list a c dependency)))
                 (base (ende-snapshot-tree store table))
                 (commit (symbol-function 'ende-tools--commit-change-set))
                 (commits 0))
            (puthash "src/a" (ende-snapshot--freeze store (cons #o755 binary)) table)
            (puthash "src/b" (ende-snapshot--freeze store (cons #o750 "created")) table)
            (remhash "src/c" table)
            (cl-labels ((issue () (ende-snapshot-save store "candidate"
                                                       (list :base base :tree (ende-snapshot-tree store table)
                                                             :passed t)))
                        (accept (id &optional job expected)
                          (ende-test--sandbox-call 'accept_changes (list :snapshot id :expected_base (or expected base))
                                                   root config (or job owner))))
              (let ((id (issue)))
                (should (string-match-p "parent" (plist-get (accept id child) :error)))
                (should-not (plist-get (accept id other) :ok))
                (should (string-match-p "expected_base" (plist-get (accept id owner "wrong") :error)))
                (remhash "other" table)
                (should (string-match-p "unauthorized" (plist-get (accept (issue)) :error)))
                (set-file-modes dependency #o600)
                (should (string-match-p "Stale" (plist-get (accept id) :error)))
                (set-file-modes dependency #o644)
                (with-temp-file a (insert "changed"))
                (should (string-match-p "Stale" (plist-get (accept id) :error)))
                (with-temp-file a (insert "old"))
                (set-file-modes a #o640)
                (should-not (file-exists-p b))
                (cl-letf (((symbol-function 'move-file-to-trash) (lambda (file &rest _) (delete-file file))))
                  (cl-letf (((symbol-function 'ende-tools--commit-change-set)
                             (lambda (set)
                               (funcall commit set)
                               (when (= (cl-incf commits) 3) (error "After third write")))))
                    (let ((reply (accept id)))
                      (should-not (plist-get reply :ok))
                      (should (= (length (plist-get reply :recovery)) 3))))
                  (should (= commits 3))
                  (should (= (file-modes a) #o640))
                  (should (equal (ende-snapshot--bytes a) "old"))
                  (should-not (file-exists-p b))
                  (should (equal (ende-snapshot--bytes c) "delete"))
                  (should (plist-get (accept id) :ok))
                  (should (= (file-modes a) #o755))
                  (should (equal (ende-snapshot--bytes a) binary))
                  (should (= (file-modes b) #o750))
                  (should-not (file-exists-p c)))))))
      (ende-test--sandbox-cleanup-owner owner)
      (ende-test--sandbox-cleanup-owner other)
      (delete-directory root t))))

(ert-deftest ende-test/sandbox-accept-keeps-its-turn-from-validation-through-sync ()
  (let* ((root (make-temp-file "ende-promote-wait-" t))
         (src (expand-file-name "src" root))
         (owner (cl-incf ende-test--sandbox-owner))
         (parent (ende--make-job :id owner :state 'running))
         (ende--retained-jobs (make-hash-table :test #'eql))
         (reader (ende-tools--reservation-create :shared t))
         cancel replies)
    (setf (ende-job-family parent) (ende--make-job-family :root parent))
    (puthash owner parent ende--retained-jobs)
    (unwind-protect
        (progn
          (make-directory src)
          (let* ((config (ende-test--sandbox-config-forms
                          root `((resource project (include "**"))
                                 (resource nested :root ,src (include "**"))
                                 (tools run_sandbox_command accept_changes)
                                 (set-tool-resources run_sandbox_command :resources project)
                                 (set-tool-resources accept_changes :resources nested project))
                          ende-test--sandbox-pin))
                 (sandbox (ende-test--sandbox-fixture owner root nil))
                 (store (ende-sandbox-store owner root))
                 (table (ende-snapshot-index store root nil))
                 (base (ende-snapshot-tree store table)))
            (puthash "src/accepted" (ende-snapshot--freeze store (cons #o644 "tested")) table)
            (ende-tools--reserve-mutation-roots (list (ende-project-normalize-root src)) reader)
            (let ((id (ende-snapshot-save store "candidate"
                                          (list :base base :tree (ende-snapshot-tree store table) :passed t)))
                  (ende-tools--execution-owner owner)
                  (ende-tools--register-cancellation-function (lambda (fn) (setq cancel fn))))
              (ende-tool-call-async
               'accept_changes (list :snapshot id :expected_base base) root config
               (lambda (reply) (push (list 'accept (current-thread) reply) replies))))
            ;; Releasing the project after the worker scan would let this writer
            ;; change a tested input before the promotion commits.
            (ende-tool-call-async 'create_file '(:path "other" :content "later") root nil
                                  (lambda (reply) (push (list 'write (current-thread) reply) replies)))
            (should cancel)
            (should-not replies)
            (ende-tools--release-mutation-roots reader)
            (ende-test--wait-for (lambda () (= (length replies) 2)) :timeout 10)
            (should (equal (mapcar #'car replies) '(write accept)))
            (dolist (reply replies)
              (should (eq main-thread (cadr reply)))
              (should (plist-get (caddr reply) :ok)))
            (should-not cancel)
            (should (equal (ende-snapshot--bytes (expand-file-name "accepted" src)) "tested"))
            (should (equal (ende-snapshot--bytes (ende-test--sandbox-workspace sandbox "src/accepted"))
                           "tested"))
            (dolist (dir (list root src))
              (should-not (gethash (ende-project-normalize-root dir) ende-tools--mutation-locks)))))
      (when cancel (funcall cancel))
      (ende-tools--release-mutation-roots reader)
      (ende-test--sandbox-cleanup-owner owner)
      (delete-directory root t))))

(ert-deftest ende-test/sandbox-candidate-freezes-before-worker-and-cancels ()
  (skip-unless (ende-test--sandbox-workspace-ready-p))
  (let* ((root (make-temp-file "ende-compose-freeze-" t)) (owner (cl-incf ende-test--sandbox-owner))
         (config (ende-test--collaboration-config root 'publish_changes))
         (store (ende-sandbox-store owner root)) (work (ende-test--collaboration-start owner root config))
         (ende-tools--execution-owner owner) (calls 0) pending cancel ids result
         (ende-tools--register-cancellation-function (lambda (function) (setq cancel function))))
    (unwind-protect
        (cl-letf (((symbol-function 'ende-sandbox--run-worker)
                   (lambda (_operation _library function args _bindings done)
                     (if (eq function 'ende-tools--workspace-worker)
                         (setq pending done)
                       (setq ids (nth 3 args) pending done)))))
          (puthash store '(("early" . 1)) ende-sandbox--publications)
          (ende-tool-call-async 'run_sandbox_command '(:changesets "published" :include_local_changes t :command "true")
                                root config (lambda (reply) (cl-incf calls) (setq result reply)))
          (should pending)
          (push '("late" . 2) (gethash store ende-sandbox--publications))
          (funcall pending '(:local "local") nil)
          (should (equal ids '("early")))
          (should (zerop calls))
          (funcall cancel)
          (funcall pending '(:conflicts []) nil)
          (should (= calls 1))
          (should-not (plist-get result :ok))
          (should-not (gethash (ende-project-normalize-root root) ende-tools--mutation-locks))
          (should (equal work (ende-sandbox-workspace (ende-sandbox-for-owner owner))))
          (should-not (cl-find owner ende-sandbox--temporary :key #'ende-sandbox-owner)))
      (ende-test--sandbox-cleanup-owner owner)
      (delete-directory root t))))

(ert-deftest ende-test/sandbox-config-inherits-only-pinned-images ()
  (let* ((root (make-temp-file "ende-sandbox-config-" t))
         (first (concat "registry.example/base@sha256:" (make-string 64 ?b)))
         (second (concat "registry.example/child@sha256:" (make-string 64 ?c))))
    (unwind-protect
        (progn
          (with-temp-buffer
            (org-mode)
            (insert (format
                     (concat "#+begin_ende\n(root %S)\n(podman-image %S)\n"
                             "(resource project (include \"**\"))\n"
                             "(tools run_sandbox_command)\n"
                             "(set-tool-resources run_sandbox_command :resources project)\n"
                             "#+end_ende\n* Parent\n** Child\n"
                             "#+begin_ende\n(podman-image %S)\n#+end_ende\n")
                     root first second))
            (let* ((document (ende-chat--build-document))
                   (child (cadr (ende-chat--document-headlines document)))
                   (configuration
                    (ende-chat-config-resolve
                     (ende-chat--document-tree document)
                     (ende-chat--document-parent document) child)))
              (should (equal (plist-get configuration :podman-image) second))))
          (let ((configuration
                 (ende-test--sandbox-config-forms
                  root
                  '((tools run_sandbox_command))
                  first)))
            (should (memq 'run_sandbox_command
                          (plist-get configuration :active-tools)))
            (should-not (assq 'run_sandbox_command
                              (plist-get configuration :tool-resources))))
          (with-temp-buffer
            (org-mode)
            (insert (ende-test--chat-config-block
                     `((root ,root) (tools run_sandbox_command)))
                    "* Sandbox\n")
            (should-error
             (ende-test--chat-config-at (ende-chat--build-document) "Sandbox")))
          (should-error (ende-test--sandbox-config root nil)
                        :type 'error)
          (should-error (ende-test--sandbox-config root "ubuntu:latest")
                        :type 'error))
      (delete-directory root t))))

(ert-deftest ende-test/sandbox-podman-args-follow-policy-scope ()
  (with-temp-buffer
    (org-mode)
    (insert (ende-test--chat-config-block
             `((root ".") (podman-image ,ende-test--sandbox-pin)
               (tools run_sandbox_command)
               (podman-args "--device=nvidia.com/gpu=0" "--env=A=two words")
               (agent-config worker)))
            "* Inherited\n** Replaced\n"
            (ende-test--chat-config-block '((podman-args "--shm-size=1g")))
            "*** Cleared\n" (ende-test--chat-config-block '((podman-args))))
    (let* ((doc (ende-chat--build-document))
           (env (ende-chat--environment doc (ende-test--chat-headline doc "Inherited")))
           (worker (alist-get 'worker (plist-get env :registry))))
      (should (equal (plist-get (plist-get env :access-policy) :podman-args)
                     '("--device=nvidia.com/gpu=0" "--env=A=two words")))
      (should-not (plist-get worker :podman-args))
      (should-not (string-search "two words" (ende-chat-config-capabilities env)))
      (should (equal (plist-get (ende-test--chat-config-at doc "Replaced") :podman-args)
                     '("--shm-size=1g")))
      (should-not (plist-get (ende-test--chat-config-at doc "Cleared") :podman-args)))))

(ert-deftest ende-test/sandbox-podman-args-reject-invalid-options ()
  (dolist (arg '(nil "" "--" "--env" "other-image" "--env=X=\0" "--name=other"
                 "--detach=false" "--pull=always" "--rootfs=true" "--entrypoint=sh"))
    (ert-info ((format "Option: %S" arg))
      (should-error (ende-test--sandbox-config-forms
                     default-directory `((podman-args ,arg))))))
  (should-error (ende-test--sandbox-config-forms
                 default-directory '((podman-args "--env=A=1") (podman-args)))))

(ert-deftest ende-test/sandbox-command-without-resources-starts-empty ()
  (let* ((root (make-temp-file "ende-sandbox-empty-" t))
         (owner (cl-incf ende-test--sandbox-owner))
         (configuration
          (ende-test--sandbox-config-forms
           root '((tools run_sandbox_command)) ende-test--sandbox-pin))
         (sandbox nil))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "project-file.txt" root)
            (insert "not copied\n"))
          (cl-letf (((symbol-function 'ende-sandbox-create)
                     (lambda (job root image podman-args)
                       (should (= job owner))
                       (should (equal image ende-test--sandbox-pin))
                       (should-not podman-args)
                       (let* ((base (make-temp-file "ende-empty-workspace-" t))
                              (workspace (expand-file-name "workspace" base)))
                         (make-directory workspace)
                         (setq sandbox
                               (ende-sandbox--create
                                :owner job :root root :base base
                                :workspace workspace))
                         (puthash job sandbox ende-sandbox--by-owner)
                         sandbox)))
                    ((symbol-function 'ende-sandbox--ensure-container)
                     (lambda (_sandbox _command _cwd _timeout callback)
                       (funcall callback '(:exit_code 0 :stdout "" :stderr "") nil))))
            (let ((result (ende-test--sandbox-call
                           "run_sandbox_command"
                           '(("command" . "true")) root configuration owner)))
              (should (plist-get result :ok))))
          (should sandbox)
          (should-not (directory-files
                       (ende-sandbox-workspace sandbox) nil "[^.]")))
      (ende-test--sandbox-cleanup-owner owner)
      (delete-directory root t))))

(ert-deftest ende-test/tool-runner-binds-its-job-id-for-dispatch ()
  (let* ((job (ende--make-job :id 765432 :state 'running :type 'chat))
         (call '(:id "tool-call" :name "probe" :arguments "{}"))
         (owner-seen nil)
         (round-finished nil)
         (ende-tools--execution-owner 'outer-owner))
    (cl-letf (((symbol-function 'ende-job-current-p)
               (lambda (_job) t))
              ((symbol-function 'ende-job-emit-event)
               (lambda (&rest _args) nil))
              ((symbol-function 'ende-tools-call-async)
               (lambda (_call _configuration callback)
                 (setq owner-seen ende-tools--execution-owner)
                 (funcall callback "{}")))
              (ende-tools--execution-owner 'outer-owner))
      (ende-agent--run-tools
       job (list call) nil
       (list :tool-name (lambda (call) (ende-tools-call-value call :name))
             :execute-tool #'ende-tools-call-async
             :tool-result-message (lambda (_job _call content) content))
       (lambda (_messages) (setq round-finished t))))
    (should round-finished)
    (should (= owner-seen (ende-job-id job)))
    (should (eq ende-tools--execution-owner 'outer-owner))))

(ert-deftest ende-test/sandbox-authorization-uses-only-assigned-files ()
  (let ((root (make-temp-file "ende-sandbox-authorization-" t)))
    (unwind-protect
        (progn
          (ende-test--sandbox-make-project root)
          (let* ((optional
                  (ende-test--sandbox-config-forms
                   root '((tools run_sandbox_command))
                   ende-test--sandbox-pin))
                 (ende-tools--access-config optional))
            (should-not
             (ende-tools--authorized-project-files 'run_sandbox_command root)))
          (let* ((configuration
                  (ende-test--sandbox-config-forms
                   root
                   '((resource project (include "**") (exclude "private/**"))
                     (tools run_sandbox_command)
                     (set-tool-resources run_sandbox_command :resources project))
                   ende-test--sandbox-pin))
                 (ende-tools--access-config configuration)
                 (files (ende-tools--authorized-project-files
                         'run_sandbox_command root)))
            (should (= (length files) 2))
            (should (member (expand-file-name "public/main.c" root) files))
            (should (member (expand-file-name "public/second.txt" root) files))
            (should-not (member (expand-file-name "private/secret.txt" root) files))
            (should-not (member (expand-file-name ".env" root) files))))
      (delete-directory root t))))

(ert-deftest ende-test/sandbox-snapshot-uses-tool-scope-without-list-limit ()
  :tags '(integration)
  (let* ((root nil)
         (owner (cl-incf ende-test--sandbox-owner))
         (sandbox nil))
    (unless (ende-test--sandbox-workspace-ready-p)
      (ert-skip "rootless Podman and a writable /dev/shm are required"))
    (setq root (make-temp-file "ende-sandbox-snapshot-" t))
    (unwind-protect
        (progn
          (ende-test--sandbox-make-project root)
          (let* ((configuration (ende-test--sandbox-config
                                 root ende-test--sandbox-pin))
                 (ende-tools-max-listed-files 1)
                 (ende-tools--access-config configuration)
                 (files (ende-tools--authorized-project-files
                         'run_sandbox_command root)))
            (should (= (length files) 2))
            (let* ((listing (ende-test--tool-call
                             "list_project_files" nil root configuration))
                   (result (plist-get listing :result)))
              (should (plist-get listing :ok))
              (should (= (length (plist-get result :files)) 1))
              (should (eq (plist-get result :truncated) t)))
            (setq sandbox
                  (ende-test--sandbox-create owner root ende-test--sandbox-pin files))
            (should (file-in-directory-p
                     (ende-sandbox-workspace sandbox) "/dev/shm/"))
            (should (file-exists-p
                     (ende-test--sandbox-workspace sandbox "public/main.c")))
            (should (file-exists-p
                     (ende-test--sandbox-workspace sandbox "public")))
            (should-not (file-exists-p
                         (ende-test--sandbox-workspace
                          sandbox "private/secret.txt")))
            (should-not (file-exists-p
                         (ende-test--sandbox-workspace sandbox ".env")))
            (with-temp-file
                (ende-test--sandbox-workspace sandbox "public/main.c")
              (insert "sandbox edit\n"))
            (should (equal
                     (with-temp-buffer
                       (insert-file-contents (expand-file-name "public/main.c" root))
                       (buffer-string))
                     "int main(void) { return 23; }\n"))))
      (when sandbox
        (ende-test--sandbox-cleanup-owner owner))
      (delete-directory root t))))

(ert-deftest ende-test/sandbox-treats-tilde-path-components-literally ()
  (let* ((root (make-temp-file "ende-sandbox-tilde-" t))
         (source (expand-file-name "src/~/foo.el" root))
         (owner (cl-incf ende-test--sandbox-owner))
         (sandbox nil))
    (unless (and (file-directory-p "/dev/shm")
                 (file-writable-p "/dev/shm")
                 (ende-sandbox--tmpfs-p (file-truename "/dev/shm")))
      (delete-directory root t)
      (ert-skip "a writable /dev/shm tmpfs is required"))
    (unwind-protect
        (progn
          (make-directory (file-name-directory source) t)
          (with-temp-file source (insert "snapshot\n"))
          (cl-letf (((symbol-function 'user-uid) (lambda () 1000))
                    ((symbol-function 'executable-find)
                     (lambda (program)
                       (and (equal program "podman") "/usr/bin/podman"))))
            (setq sandbox
                  (ende-test--sandbox-create
                   owner root ende-test--sandbox-pin (list source))))
          (let ((sandbox-file
                 (ende-test--sandbox-workspace sandbox "src/~/foo.el")))
            (should (file-in-directory-p sandbox-file
                                         (ende-sandbox-workspace sandbox)))
            (should (equal (with-temp-buffer
                             (insert-file-contents sandbox-file)
                             (buffer-string))
                           "snapshot\n"))
            (with-temp-file source (insert "synchronized\n"))
            (ende-sandbox-sync-file sandbox source "src/~/foo.el")
            (should (equal (with-temp-buffer
                             (insert-file-contents sandbox-file)
                             (buffer-string))
                           "synchronized\n"))))
      (ende-test--sandbox-cleanup-owner owner)
      (delete-directory root t))))

(ert-deftest ende-test/sandbox-mirrors-committed-source-changes ()
  (let* ((root (make-temp-file "ende-sandbox-sync-" t))
         (source (expand-file-name "src/foo.el" root))
         (created (expand-file-name "src/generated/deeper/new.el" root))
         (owner (cl-incf ende-test--sandbox-owner))
         (sandbox nil))
    (unwind-protect
        (ende-test--with-private-trash
          (make-directory (file-name-directory source) t)
          (make-directory (file-name-directory created) t)
          (with-temp-file source (insert "version A\n"))
          (let* ((configuration
                  (ende-test--sandbox-config-forms
                   root
                   '((resource source (include "src/**"))
                     (tools run_sandbox_command edit_file create_file delete_file)
                     (set-tool-resources run_sandbox_command :resources source)
                     (set-tool-resources edit_file create_file delete_file
                                         :resources source))
                   ende-test--sandbox-pin))
                 (ende-tools--execution-owner owner))
             (setq sandbox
                   (ende-test--sandbox-fixture owner root (list source)))
             (let ((artifact
                    (ende-test--sandbox-workspace sandbox "agent/build.log")))
               (make-directory (file-name-directory artifact) t)
               (with-temp-file artifact (insert "sandbox-only\n")))
             (should (equal
                     (with-temp-buffer
                       (insert-file-contents
                        (ende-test--sandbox-workspace sandbox "src/foo.el"))
                       (buffer-string))
                     "version A\n"))
            (let ((edited
                   (ende-test--tool-call
                    'edit_file
                    (list :path "src/foo.el"
                          :edits (list (ende-test--anchor-edit
                                        "version A" "replace" "version B")))
                       root configuration)))
                 (should (plist-get edited :ok)))
             (should (eq sandbox (ende-sandbox-for-owner owner)))
             (should (equal
                      (with-temp-buffer
                        (insert-file-contents
                         (ende-test--sandbox-workspace
                          sandbox "agent/build.log"))
                        (buffer-string))
                      "sandbox-only\n"))
            (should (equal
                     (with-temp-buffer
                       (insert-file-contents
                        (ende-test--sandbox-workspace sandbox "src/foo.el"))
                       (buffer-string))
                     "version B\n"))
            (let ((created-call
                   (ende-test--tool-call
                    'create_file
                    (list :path "src/generated/deeper/new.el"
                          :content "created\n")
                    root configuration)))
              (should (plist-get created-call :ok)))
            (should (equal
                     (with-temp-buffer
                       (insert-file-contents
                        (ende-test--sandbox-workspace
                         sandbox "src/generated/deeper/new.el"))
                       (buffer-string))
                     "created\n"))
            (let ((deleted
                   (ende-test--tool-call 'delete_file '(:path "src/foo.el")
                                   root configuration)))
              (should (plist-get deleted :ok)))
            (should-not
             (file-exists-p
              (ende-test--sandbox-workspace sandbox "src/foo.el")))
            (let* ((sandbox-file
                    (ende-test--sandbox-workspace
                     sandbox "src/generated/deeper/new.el"))
                   (base (ende-sandbox-base sandbox)))
              (delete-file sandbox-file)
              (make-symbolic-link "/etc/passwd" sandbox-file)
              (let ((edited
                     (ende-test--tool-call
                      'edit_file
                      (list :path "src/generated/deeper/new.el"
                            :edits (list (ende-test--anchor-edit
                                          "created" "replace" "modified")))
                      root configuration)))
                (should (plist-get edited :ok)))
              (should (equal
                       (with-temp-buffer
                         (insert-file-contents created)
                         (buffer-string))
                       "modified\n"))
              (should-not (ende-sandbox-for-owner owner))
              (ende-test--sandbox-wait-clean (list owner))
              (should-not (file-exists-p base))
               (setq sandbox nil))))
       (ende-test--sandbox-cleanup-owner owner)
       (delete-directory root t))))

(ert-deftest ende-test/sandbox-is-untouched-when-host-batch-rolls-back ()
  (let* ((root (make-temp-file "ende-sandbox-host-rollback-" t))
         (first (expand-file-name "src/first.el" root))
         (second (expand-file-name "src/second.el" root))
         (owner (cl-incf ende-test--sandbox-owner))
         (sandbox nil)
         (configuration
          (ende-test--sandbox-config-forms
           root
           '((resource source (include "src/**"))
             (tools apply_patch run_sandbox_command)
             (set-tool-resources apply_patch run_sandbox_command :resources source))
           ende-test--sandbox-pin))
         (patch (concat "*** Begin Patch\n"
                        "*** Update File: src/first.el\n@@\n-old\n+new\n"
                        "*** Update File: src/second.el\n@@\n-old\n+new\n"
                        "*** End Patch\n"))
         (commit (symbol-function 'ende-tools--commit-change-set))
         (count 0))
    (unwind-protect
        (progn
          (make-directory (file-name-directory first) t)
          (with-temp-file first (insert "old\n"))
          (with-temp-file second (insert "old\n"))
          (setq sandbox
                (ende-test--sandbox-fixture owner root (list first second)))
          (let ((ende-tools--execution-owner owner))
             (cl-letf (((symbol-function 'ende-tools--commit-change-set)
                       (lambda (change-set)
                         (setq count (1+ count))
                         (if (= count 2)
                             (error "injected later commit failure")
                           (funcall commit change-set)))))
              (let ((failure
                     (ende-test--tool-call
                      "apply_patch" (list (cons "patch" patch))
                      root configuration)))
                (should-not (plist-get failure :ok))
                (should (string-match-p "injected later commit failure"
                                        (plist-get failure :error))))))
          (dolist (path (list first second))
            (should (equal (with-temp-buffer
                             (insert-file-contents path)
                             (buffer-string))
                           "old\n")))
          (dolist (relative '("src/first.el" "src/second.el"))
            (should (equal (with-temp-buffer
                             (insert-file-contents
                              (ende-test--sandbox-workspace sandbox relative))
                             (buffer-string))
                           "old\n")))
          (should (eq sandbox (ende-sandbox-for-owner owner))))
      (ende-test--sandbox-cleanup-owner owner)
      (delete-directory root t))))

(ert-deftest ende-test/sandbox-cleanup-can-retry-and-traverse-private-trees ()
  (let* ((base (make-temp-file "ende-sandbox-cleanup-" t))
         (outside (make-temp-file "ende-sandbox-outside-" t))
         (owner (cl-incf ende-test--sandbox-owner))
         (sandbox (ende-sandbox--create :owner owner :base base))
         (locked (expand-file-name "locked" base)))
    (unwind-protect
        (progn
          (puthash owner sandbox ende-sandbox--by-owner)
          (make-directory locked)
          (make-symbolic-link outside (expand-file-name "link" locked))
          (set-file-modes locked 0)
          (cl-letf (((symbol-function 'ende-worker-run)
                     (lambda (_library _function _arguments _bindings callback
                                       &optional _register)
                       (funcall callback nil "Deletion failed"))))
            (ende-sandbox-invalidate sandbox))
          (should-not (ende-sandbox-for-owner owner))
          (should (memq sandbox ende-sandbox--retired))
          (ende-reload)
          (ende-test--sandbox-cleanup-owner owner)
          (should-not (file-exists-p base))
          (should-not (memq sandbox ende-sandbox--retired))
          (should (file-directory-p outside)))
      (ende-test--sandbox-cleanup-owner owner)
      (delete-directory outside t))))

(ert-deftest ende-test/sandbox-sync-failure-keeps-host-edit-and-recreates-sandbox ()
  (let* ((root (make-temp-file "ende-sandbox-sync-failure-" t))
         (source (expand-file-name "src/main.el" root))
         (owner (cl-incf ende-test--sandbox-owner))
         (sandbox nil)
         (fresh nil)
         (configuration
          (ende-test--sandbox-config-forms
           root
           '((resource source (include "src/**"))
             (tools edit_file run_sandbox_command)
             (set-tool-resources edit_file run_sandbox_command :resources source))
           ende-test--sandbox-pin)))
    (unwind-protect
        (progn
          (make-directory (file-name-directory source) t)
          (with-temp-file source (insert "before\n"))
          (setq sandbox (ende-test--sandbox-fixture owner root (list source)))
          (let ((old-base (ende-sandbox-base sandbox))
                (ende-tools--execution-owner owner)
                (actions nil))
            (setf (ende-sandbox-started sandbox) t
                  (ende-sandbox-container sandbox) "container")
            (cl-letf (((symbol-function 'ende-sandbox--run-worker)
                       (lambda (_operation _library _function _arguments _bindings callback)
                         (funcall callback nil "injected sandbox sync failure")))
                      ((symbol-function 'ende-sandbox--container-running-p)
                       (lambda (_sandbox callback) (funcall callback t nil)))
                      ((symbol-function 'ende-sandbox--podman-action)
                       (lambda (_sandbox action callback)
                         (push action actions)
                         (funcall callback "" nil)))
                      ((symbol-function 'ende-sandbox--remove-container)
                       (lambda (sandbox callback)
                         (setf (ende-sandbox-container sandbox) nil)
                         (funcall callback t))))
              (let ((edited
                     (ende-test--tool-call
                      "edit_file"
                      (list (cons "path" "src/main.el")
                            (cons "edits"
                                  (list (ende-test--anchor-edit
                                         "before" "replace" "committed"))))
                      root configuration)))
                (should (plist-get edited :ok))
                (should (string-match-p
                         "Host changes were committed"
                         (plist-get (plist-get edited :result) :sandbox_warning))))
            (should (equal actions '("pause")))
            (should (equal (with-temp-buffer
                             (insert-file-contents source)
                             (buffer-string))
                           "committed\n"))
            (should-not (ende-sandbox-for-owner owner))
            (ende-test--sandbox-wait-clean (list owner))
            (should-not (file-exists-p old-base))))
          (cl-letf (((symbol-function 'ende-sandbox-create)
                     (lambda (new-owner new-root _image _podman-args)
                       (setq fresh
                             (ende-test--sandbox-fixture
                              new-owner new-root nil))))
                    ((symbol-function 'ende-sandbox--ensure-container)
                     (lambda (new-sandbox _command _cwd _timeout callback)
                       (let ((text
                              (with-temp-buffer
                                (insert-file-contents
                                 (ende-test--sandbox-workspace
                                  new-sandbox "src/main.el"))
                                (buffer-string))))
                         (funcall callback
                                   (ende-sandbox--result
                                    0 text "" nil nil)
                                   nil)))))
            (let ((result
                   (ende-test--sandbox-call
                    "run_sandbox_command" '(("command" . "cat src/main.el"))
                    root configuration owner)))
              (should (plist-get result :ok))
              (should (equal (plist-get (plist-get result :result) :stdout)
                             "committed\n")))
             (should fresh)
             (should-not (eq sandbox fresh))
             (should (eq fresh (ende-sandbox-for-owner owner)))))
      (ende-test--sandbox-cleanup-owner owner)
      (delete-directory root t))))

(ert-deftest ende-test/sandbox-quiesces-source-batches-and-copy-back ()
  (let* ((root (make-temp-file "ende-sandbox-quiesce-" t))
         (first (expand-file-name "src/first.el" root))
         (second (expand-file-name "src/second.el" root))
         (output (expand-file-name "out/generated.bin" root))
         (owner (cl-incf ende-test--sandbox-owner))
         (sandbox nil)
         (container "fake-container")
         (paused nil)
         (actions nil)
         (configuration
          (ende-test--sandbox-config-forms
           root
           '((resource source (include "src/**"))
             (resource output (include "out/**"))
             (tools apply_patch run_sandbox_command copy_from_sandbox)
             (set-tool-resources apply_patch run_sandbox_command :resources source)
             (set-tool-resources copy_from_sandbox :resources output))
           ende-test--sandbox-pin))
         (patch (concat "*** Begin Patch\n"
                        "*** Update File: src/first.el\n@@\n-old\n+first updated\n"
                        "*** Update File: src/second.el\n@@\n-old\n+second updated\n"
                        "*** End Patch\n"))
         (run-worker (symbol-function 'ende-sandbox--run-worker)))
    (unwind-protect
        (progn
          (make-directory (file-name-directory first) t)
          (make-directory (expand-file-name "out" root) t)
          (with-temp-file first (insert "old\n"))
          (with-temp-file second (insert "old\n"))
          (with-temp-file output (insert "previous output\n"))
          (setq sandbox
                (ende-test--sandbox-fixture owner root (list first second)))
          (setf (ende-sandbox-container sandbox) container
                (ende-sandbox-started sandbox) t)
          (let ((ende-tools--execution-owner owner))
            (cl-letf (((symbol-function 'ende-sandbox--container-running-p)
                       (lambda (_sandbox callback)
                         (run-at-time 0 nil callback t nil)))
                      ((symbol-function 'ende-sandbox--podman-action)
                       (lambda (_sandbox action callback)
                         (push action actions)
                         (run-at-time
                          0 nil (lambda ()
                                  (setq paused (equal action "pause"))
                                  (funcall callback "" nil)))))
                      ((symbol-function 'ende-sandbox--run-worker)
                       (lambda (operation library function arguments bindings callback)
                         (should paused)
                         (funcall run-worker
                                  operation library function arguments bindings
                                  (lambda (value error)
                                    (should paused)
                                    (funcall callback value error))))))
              (let ((edited
                     (ende-test--tool-call
                      "apply_patch" (list (cons "patch" patch))
                      root configuration)))
                (should (plist-get edited :ok)))
              (should (eq sandbox (ende-sandbox-for-owner owner)))
              (should (equal container (ende-sandbox-container sandbox)))
              (should (equal (nreverse (copy-sequence actions))
                             '("pause" "unpause")))
              (should-not paused)
              (let ((artifact
                     (ende-test--sandbox-workspace sandbox "agent.log")))
                (with-temp-file artifact (insert "built by sandbox\n")))
              (let ((copied
                     (ende-test--sandbox-call
                      "copy_from_sandbox"
                      '(("source" . "agent.log")
                        ("destination" . "out/generated.bin"))
                      root configuration owner)))
                (should (plist-get copied :ok))
                (should (= (plist-get (plist-get copied :result) :edit_count) 0)))
              (should (eq sandbox (ende-sandbox-for-owner owner)))
              (should (equal container (ende-sandbox-container sandbox)))
              (should (equal (nreverse (copy-sequence actions))
                             '("pause" "unpause" "pause" "unpause")))
              (should-not paused)
              (should (equal (with-temp-buffer
                               (insert-file-contents output)
                               (buffer-string))
                              "built by sandbox\n"))
              (cl-letf (((symbol-function 'ende-sandbox--run-worker)
                         (lambda (operation library function arguments bindings callback)
                           (funcall run-worker
                                    operation library function arguments bindings
                                    (lambda (value error)
                                      (with-temp-file output (insert "concurrent edit\n"))
                                      (funcall callback value error))))))
                (let ((copied
                       (ende-test--sandbox-call
                        "copy_from_sandbox"
                        '(("source" . "agent.log")
                          ("destination" . "out/generated.bin"))
                        root configuration owner)))
                  (should-not (plist-get copied :ok))))
              (should (equal (with-temp-buffer
                               (insert-file-contents output)
                               (buffer-string))
                             "concurrent edit\n"))
              (should (eq sandbox (ende-sandbox-for-owner owner)))
              (let ((accessed nil)
                    (failure nil))
                (cl-letf (((symbol-function 'ende-sandbox--podman-action)
                           (lambda (_sandbox action callback)
                             (funcall callback ""
                                      (and (equal action "unpause")
                                           "injected unpause failure"))))
                          ((symbol-function 'ende-sandbox--remove-container)
                           (lambda (_sandbox callback)
                             (funcall callback nil))))
                  (ende-sandbox-with-quiesced-workspace
                   sandbox
                   (lambda (_operation done)
                     (setq accessed t)
                     (funcall done t nil))
                   (lambda (_value error) (setq failure error)))
                  (ende-test--wait-for (lambda () failure)))
                (should (equal failure "injected unpause failure"))
                (should accessed)
                (should-not (ende-sandbox-for-owner owner))))))
      (when sandbox
        (setf (ende-sandbox-container sandbox) nil
              (ende-sandbox-started sandbox) nil)
        (ende-sandbox--dispose sandbox))
      (ende-test--sandbox-cleanup-owner owner)
      (delete-directory root t))))

(ert-deftest ende-test/sandbox-preparation-is-owned-and-cancellable ()
  (dolist (immediate '(t nil))
    (let* ((root (make-temp-file "ende-sandbox-prepare-cancel-" t))
           (owner (cl-incf ende-test--sandbox-owner))
           (sandbox (ende-test--sandbox-fixture owner root nil))
           (cancel nil)
           (prepared nil)
           (stopped nil)
           (calls 0))
      (unwind-protect
          (cl-letf (((symbol-function 'ende-sandbox--ensure-container)
                     (lambda (&rest _args)
                       (ert-fail "cancelled preparation must not start a container"))))
            (let ((ende-sandbox--by-owner (make-hash-table :test #'eql)))
              (should-error
               (ende-sandbox-run-command sandbox "true" "." 30 #'ignore nil)))
            (ende-sandbox-run-command
             sandbox "true" "." 30
             (lambda (result error)
               (cl-incf calls)
               (should-not result)
               (should (string-match-p "cancelled" error)))
             (lambda (function)
               (setq cancel function)
               (when (and immediate function) (funcall function)))
             (lambda (operation done)
               (setq prepared done)
               (setf (ende-sandbox--operation-worker-cancel operation)
                     (lambda () (setq stopped t)))))
            (if immediate
                (should-not prepared)
              (should (gethash sandbox ende-sandbox--operations))
              (funcall cancel)
              (should stopped)
              (funcall prepared t nil))
            (should (= calls 1))
            (should-not (ende-sandbox-for-owner owner)))
        (ende-test--sandbox-cleanup-owner owner)
        (delete-directory root t)))))

(ert-deftest ende-test/sandbox-sibling-preparations-share-project-reads ()
  (let* ((root (make-temp-file "ende-sandbox-siblings-" t))
         (parent (cl-incf ende-test--sandbox-owner))
         (owners (cl-loop repeat 3 collect (cl-incf ende-test--sandbox-owner)))
         (config (ende-test--sandbox-config root ende-test--sandbox-pin))
         (write '(:path "competing.txt" :content "other"))
         pending cancel commands replies)
    (unwind-protect
        (cl-letf (((symbol-function 'ende-sandbox-family-owner) (lambda (_owner) parent))
                  ((symbol-function 'ende-sandbox-create)
                   (lambda (owner root _image _args) (ende-test--sandbox-fixture owner root nil)))
                  ((symbol-function 'ende-sandbox--run-worker)
                   (lambda (_operation _library _function _args _bindings done)
                     (push done pending)))
                  ((symbol-function 'ende-sandbox--ensure-container)
                   (lambda (_sandbox _command _cwd _timeout done) (push done commands))))
          (dolist (owner owners)
            (let ((ende-tools--execution-owner owner)
                  (ende-tools--register-cancellation-function
                   (and (= owner (car owners)) (lambda (function) (setq cancel function)))))
              (ende-tool-call-async 'run_sandbox_command '(:command "true") root config
                                    (lambda (reply) (push reply replies)))))
          (should (= (length pending) 3))
          (should-not replies)
          (pcase-let ((`(,last ,middle ,first) pending))
            (funcall cancel)
            (funcall first t nil) ; A late completion after cancellation.
            (should (= (length replies) 1))
            (should-not (plist-get (pop replies) :ok))
            (should-not (plist-get (ende-tool-call 'create_file write root config) :ok))
            (funcall last t nil)
            (should (= (length commands) 1))
            (should-not (plist-get (ende-tool-call 'create_file write root config) :ok))
            (funcall middle t nil))
          (should (= (length commands) 2))
          (should (plist-get (ende-tool-call 'create_file write root config) :ok))
          (dolist (done commands) (funcall done (ende-sandbox--result 0 "" "" nil nil) nil))
          (should (= (length replies) 2))
          (dolist (reply replies) (should (plist-get reply :ok))))
      (mapc #'ende-test--sandbox-cleanup-owner owners)
      (ende-test--sandbox-cleanup-owner parent)
      (delete-directory root t))))

(ert-deftest ende-test/sandbox-waiting-reads-cancel-and-resume-on-main ()
  (let* ((root (make-temp-file "ende-sandbox-wait-" t))
         (writer (cl-incf ende-test--sandbox-owner))
         (readers (cl-loop repeat 3 collect (cl-incf ende-test--sandbox-owner)))
         (config (ende-test--sandbox-config root ende-test--sandbox-pin))
         (cancels (make-hash-table))
         sync replies started tick thread)
    (unwind-protect
        (cl-letf (((symbol-function 'ende-sandbox-create)
                   (lambda (owner root _image _args) (ende-test--sandbox-fixture owner root nil)))
                  ((symbol-function 'ende-sandbox--run-worker)
                   (lambda (op _library fn _args _bindings done)
                     (if (eq fn 'ende-tools--sync-sandbox-workspace)
                         (setq sync done)
                       (push (cons (ende-sandbox-owner (ende-sandbox--operation-sandbox op))
                                   (current-thread)) started)
                       (funcall done t nil))))
                  ((symbol-function 'ende-sandbox--ensure-container)
                   (lambda (_sandbox _command _cwd _timeout done)
                     (funcall done (ende-sandbox--result 0 "" "" nil nil) nil))))
          (ende-test--sandbox-fixture writer root nil)
          (dolist (id (cons writer readers))
            (let* ((owner id) (ende-tools--execution-owner owner)
                   (ende-tools--register-cancellation-function
                    (lambda (cancel) (puthash owner cancel cancels))))
              (ende-tool-call-async
               (if (= owner writer) 'create_file 'run_sandbox_command)
               (if (= owner writer) '(:path "f" :content "1") '(:command "true"))
               root config (lambda (reply) (push (list owner (current-thread) reply) replies)))))
          (should sync)
          (run-at-time 0 nil (lambda () (setq tick t)))
          (ende-test--wait-for (lambda () tick) :timeout 2)
          (should-not (or started replies))
          ;; A nested sentinel can cancel an operation on a pipe writer.  Its
          ;; private timer list must not consume the reader wakeup.
          (ende-worker-start-writer
           (lambda ()
             (setq thread (current-thread))
             (funcall (gethash (car readers) cancels))
             (funcall (gethash writer cancels)))
           "ende-test-cancel-sync")
          (ende-test--wait-for (lambda () (= (length replies) 4)) :timeout 3)
          (should (and thread (not (eq thread main-thread))))
          (should (= (length started) 2))
          (dolist (id (cdr readers)) (should (eq main-thread (alist-get id started))))
          (dolist (id (cons writer readers))
            (pcase-let ((`(,where ,reply) (alist-get id replies)))
              (should (eq main-thread where))
              (should (eq (plist-get reply :ok) (not (= id (car readers)))))
              (should-not (gethash id cancels))))
          (should-not (gethash (ende-project-normalize-root root) ende-tools--mutation-locks)))
      (mapc #'ende-test--sandbox-cleanup-owner (cons writer readers))
      (delete-directory root t))))

(ert-deftest ende-test/sandbox-waiting-writer-precedes-later-read-through-sync ()
  (let* ((root (make-temp-file "ende-sandbox-fair-" t))
         (owners (cl-loop repeat 3 collect (cl-incf ende-test--sandbox-owner)))
         (config (ende-test--sandbox-config root ende-test--sandbox-pin))
         (path (expand-file-name "created" root))
         pending sync started replies)
    (unwind-protect
        (cl-letf (((symbol-function 'ende-sandbox-create)
                   (lambda (owner root _image _args) (ende-test--sandbox-fixture owner root nil)))
                  ((symbol-function 'ende-sandbox--run-worker)
                   (lambda (op _library fn _args _bindings done)
                     (push (cons (ende-sandbox-owner (ende-sandbox--operation-sandbox op))
                                 (current-thread)) started)
                     (cond ((eq fn 'ende-tools--sync-sandbox-workspace) (setq sync done))
                           (pending (funcall done t nil))
                           (t (setq pending done)))))
                  ((symbol-function 'ende-sandbox--ensure-container)
                   (lambda (_sandbox _command _cwd _timeout done)
                     (funcall done (ende-sandbox--result 0 "" "" nil nil) nil))))
          (ende-test--sandbox-fixture (cadr owners) root nil)
          (dolist (owner owners)
            (let ((ende-tools--execution-owner owner) (writer (= owner (cadr owners))))
              (ende-tool-call-async
               (if writer 'create_file 'run_sandbox_command)
               (if writer '(:path "created" :content "ready") '(:command "true"))
               root config (lambda (reply) (push reply replies)))))
          (should (equal (mapcar #'car started) (list (car owners))))
          (should-not (or replies (file-exists-p path)))
          (funcall pending t nil)
          (ende-test--wait-for (lambda () sync) :timeout 2)
          (should (equal (ende-snapshot--bytes path) "ready"))
          (should (= (length started) 2))
          (should (= (length replies) 1))
          (funcall sync t nil)
          (ende-test--wait-for (lambda () (= (length replies) 3)) :timeout 2)
          (should (equal (nreverse started) (mapcar (lambda (id) (cons id main-thread)) owners)))
          (dolist (reply replies) (should (plist-get reply :ok)))
          (should-not (gethash (ende-project-normalize-root root) ende-tools--mutation-locks)))
      (mapc #'ende-test--sandbox-cleanup-owner owners)
      (delete-directory root t))))

(ert-deftest ende-test/sandbox-project-reads-exclude-competing-mutations ()
  (dolist (prepare '(t nil))
    (dolist (cancel '(t nil))
      (let* ((root (make-temp-file "ende-sandbox-isolation-" t))
             (owner (cl-incf ende-test--sandbox-owner))
             (configuration (ende-test--sandbox-config root ende-test--sandbox-pin))
             (pending nil)
             (cancellation nil)
             (calls 0)
             (ende-tools--execution-owner owner)
             (ende-tools--register-cancellation-function
              (lambda (function) (setq cancellation function))))
        (unwind-protect
            (cl-letf (((symbol-function 'ende-sandbox-create)
                       (lambda (owner root _image _podman-args)
                         (ende-test--sandbox-fixture owner root nil)))
                      ((symbol-function 'ende-sandbox--ensure-container)
                       (lambda (_sandbox _command _cwd _timeout callback)
                         (funcall callback (ende-sandbox--result 0 "" "" nil nil) nil)))
                      ((symbol-function 'ende-sandbox--run-worker)
                       (lambda (_operation _library _function _arguments _bindings callback)
                         (setq pending callback))))
              (unless prepare (ende-test--sandbox-fixture owner root nil))
              (ende-tool-call-async
               (if prepare "run_sandbox_command" "create_file")
               (if prepare '(("command" . "true"))
                 '(("path" . "first.txt") ("content" . "first")))
               root configuration (lambda (_result) (cl-incf calls)))
              (should pending)
              (should (zerop calls))
              (let ((ende-tools--execution-owner nil)
                    (arguments '(("path" . "competing.txt") ("content" . "other"))))
                (should-not (plist-get (ende-tool-call "create_file" arguments
                                                      root configuration) :ok))
                (if cancel (funcall cancellation) (funcall pending t nil))
                (should (= calls 1))
                (should (plist-get (ende-tool-call "create_file" arguments
                                                  root configuration) :ok))))
          (ende-test--sandbox-cleanup-owner owner)
          (delete-directory root t))))))

(ert-deftest ende-test/sandbox-deletion-collision-invalidates-without-recursion ()
  (let* ((root (make-temp-file "ende-sandbox-delete-collision-" t))
         (source (expand-file-name "src/main.el" root))
         (owner (cl-incf ende-test--sandbox-owner))
         (sandbox nil)
         (configuration
          (ende-test--sandbox-config-forms
           root
           '((resource source (include "src/**"))
             (tools delete_file run_sandbox_command)
             (set-tool-resources delete_file run_sandbox_command :resources source))
           ende-test--sandbox-pin)))
    (unwind-protect
        (ende-test--with-private-trash
          (make-directory (file-name-directory source) t)
          (with-temp-file source (insert "source\n"))
          (setq sandbox (ende-test--sandbox-fixture owner root (list source)))
          (let* ((sandbox-path
                  (ende-test--sandbox-workspace sandbox "src/main.el"))
                 (sentinel (expand-file-name "agent-data" sandbox-path)))
            (delete-file sandbox-path)
            (make-directory sandbox-path)
            (with-temp-file sentinel (insert "keep this subtree\n")))
          (setf (ende-sandbox-container sandbox) "fake-container"
                (ende-sandbox-started sandbox) t)
          (let ((ende-tools--execution-owner owner))
            (cl-letf (((symbol-function 'ende-sandbox--container-running-p)
                       (lambda (_sandbox callback)
                         (run-at-time 0 nil callback t nil)))
                      ((symbol-function 'ende-sandbox--podman-action)
                       (lambda (_sandbox _action callback)
                         (funcall callback "" nil)))
                      ((symbol-function 'ende-sandbox--remove-container)
                       (lambda (_sandbox callback) (funcall callback nil))))
              (let ((deleted
                     (ende-test--tool-call 'delete_file '(:path "src/main.el")
                                     root configuration)))
                (should (plist-get deleted :ok))))
          (should-not (file-exists-p source))
          (should-not (ende-sandbox-for-owner owner))
          (let ((sandbox-path
                 (ende-test--sandbox-workspace sandbox "src/main.el")))
            (should (file-directory-p sandbox-path))
            (should (equal (with-temp-buffer
                             (insert-file-contents
                              (expand-file-name "agent-data" sandbox-path))
                             (buffer-string))
                           "keep this subtree\n")))))
      (when sandbox
        (setf (ende-sandbox-container sandbox) nil
              (ende-sandbox-started sandbox) nil)
        (ende-sandbox--dispose sandbox))
      (ende-test--sandbox-wait-clean (list owner))
      (delete-directory root t))))

(ert-deftest ende-test/sandbox-startup-preserves-literal-podman-args ()
  (let* ((args '("--device=nvidia.com/gpu=0" "--env=A=two words" "--env=B=$A"))
         (sandbox (ende-sandbox--create :workspace "/workspace"
                                        :image ende-test--sandbox-pin
                                        :podman-args args))
         (expected (append args '("--name" "test"))))
    (cl-letf (((symbol-function 'ende-sandbox--podman-prefix)
               (lambda (_sandbox) '("podman"))))
      (let ((argv (ende-sandbox--run-container-argv sandbox "test")))
        (should (equal (seq-take (member (car args) argv) (length expected))
                       expected))))))

(defun ende-test--sandbox-shell (command &optional no-bash)
  "Run COMMAND with the real exec argv minus Podman.
With NO-BASH, substitute a non-executable file for the image's Bash."
  (let ((sandbox (ende-sandbox--create :workspace default-directory :container "test"))
        (spawn (symbol-function 'ende-sandbox--spawn))
        result failure)
    (cl-letf (((symbol-function 'ende-sandbox--podman-prefix) #'ignore)
              ((symbol-function 'ende-sandbox--spawn)
               (lambda (box argv &rest args)
                 (should (equal (seq-take argv 4) '("exec" "--workdir" "/workspace" "test")))
                 (let ((shell (nthcdr 4 argv)))
                   (when no-bash
                     (setq shell (cl-substitute "/dev/null" "/bin/bash" shell :test #'equal)))
                   (apply spawn box shell args)))))
      (unwind-protect
          (progn
            (ende-sandbox--exec sandbox command "." 5
                                (lambda (value error) (setq result value failure error)))
            (ende-test--wait-for (lambda () (or result failure)) :timeout 6)
            (should-not failure)
            result)
        (ende-sandbox--cancel-process sandbox)))))

(ert-deftest ende-test/sandbox-shell-bash-expands-braces-once ()
  (skip-unless (file-executable-p "/bin/bash"))
  (let ((result (ende-test--sandbox-shell
                 (concat "dir='two words'; printf '<%s>' \"$dir\"/{a,b} '{a,b}' '$dir'; "
                         "printf failed >&2; exit 127"))))
    (should (equal (plist-get result :stdout) "<two words/a><two words/b><{a,b}><$dir>"))
    (should (equal (plist-get result :stderr) "failed"))
    (should (= (plist-get result :exit_code) 127))
    (should-not (plist-get result :process_ok))))

(ert-deftest ende-test/sandbox-shell-falls-back-without-executable-bash ()
  (let ((result (ende-test--sandbox-shell "printf '%s' \"$0\"" t)))
    (should (plist-get result :process_ok))
    (should (equal (plist-get result :stdout) "/bin/sh"))))

(ert-deftest ende-test/sandbox-startup-error-describes-status-and-output ()
  (dolist (entry
           '(((125 "" "Error: image not known\n" nil nil nil)
              "sandbox could not be started: Podman exited with status 125\nPodman stderr:\nError: image not known\n")
             ((125 "runtime diagnostic\n" "" nil nil nil)
              "sandbox could not be started: Podman exited with status 125\nPodman stdout:\nruntime diagnostic\n")
             ((125 "partial out" "partial err" t t nil)
              "sandbox could not be started: Podman exited with status 125\nPodman stderr (truncated):\npartial err\nPodman stdout (truncated):\npartial out")
             ((125 "" "" nil nil nil)
              "sandbox could not be started: Podman exited with status 125")))
    (should (equal (apply #'ende-sandbox--startup-error (car entry))
                   (cadr entry))))
  (let ((ende-sandbox--startup-timeout 7))
    (should
     (equal (ende-sandbox--startup-error
             124 "" "Error: still starting\n" nil nil t)
            (concat "sandbox could not be started: "
                    "Podman startup timed out after 7 seconds (exit status 124)\n"
                    "Podman stderr:\nError: still starting\n")))))

(ert-deftest ende-test/sandbox-nested-sentinel-resumes-on-main ()
  :tags '(integration)
  (let* ((sandbox (ende-sandbox--create))
         writer calls timer fired
         (process
          (ende-sandbox--spawn
           sandbox '("sh" "-c" "read line; printf out; printf err >&2; exit 7") 10
           (lambda (&rest result)
             (push (cons (current-thread) result) calls)
             (setq timer (run-at-time 0 nil (lambda () (setq fired (current-thread))))))))
         (sentinel (process-sentinel process))
         (timeout (process-get process 'ende-sandbox-timer)))
    (unwind-protect
        (progn
          ;; Hold the child at read until its real exit can be routed through a writer.
          (set-process-sentinel
           process
           (lambda (proc event)
             (ende-worker-start-writer
              (lambda ()
                (setq writer (current-thread))
                (funcall sentinel proc event))
              "sandbox-test-writer")))
          (process-send-eof process)
          (ende-test--wait-for (lambda () calls) :timeout 3 :description "sandbox completion")
          (should (and writer (not (eq writer main-thread))))
          (should (equal calls (list (list main-thread 7 "out" "err" nil nil nil))))
          (should-not (ende-sandbox-process sandbox))
          (should-not (memq timeout timer-list))
          (ende-test--wait-for (lambda () fired) :timeout 3 :description "sandbox continuation")
          (should (eq fired main-thread)))
      (ende-sandbox--cancel-process sandbox)
      (cancel-timer timeout)
      (when timer (cancel-timer timer)))))

(ert-deftest ende-test/sandbox-cancellation-stops-writers-before-disposal ()
  (let* ((root (make-temp-file "ende-sandbox-cancel-" t))
         (owner (cl-incf ende-test--sandbox-owner))
         (sandbox (ende-test--sandbox-fixture owner root nil))
         (startup nil)
         (remove nil)
         (cancel nil)
         (stopped nil)
         (calls 0))
    (unwind-protect
        (cl-letf (((symbol-function 'ende-sandbox--run-container-argv)
                   (lambda (_sandbox _name) '("podman" "run")))
                  ((symbol-function 'ende-sandbox--spawn)
                   (lambda (_sandbox _argv _timeout callback)
                     (setq startup callback)))
                  ((symbol-function 'ende-sandbox--cancel-process)
                   (lambda (_sandbox) (setq stopped t)))
                  ((symbol-function 'ende-sandbox--remove-container)
                   (lambda (_sandbox callback)
                     (should stopped)
                     (should (file-directory-p (ende-sandbox-base sandbox)))
                     (setq remove callback)))
                  ((symbol-function 'ende-sandbox--exec)
                   (lambda (&rest _args)
                     (ert-fail "a cancelled startup must not execute a command"))))
          (ende-sandbox-run-command
           sandbox "true" "." 30
           (lambda (&rest _)
             (cl-incf calls)
             (error "terminal observer failed"))
           (lambda (function) (setq cancel function)))
          (should (functionp cancel))
          (should-error
           (ende-sandbox-run-command sandbox "true" "." 30 #'ignore nil))
          (should-error (funcall cancel))
          (should (= calls 1))
          (should (ende-sandbox-closing sandbox))
          (should (ende-sandbox-cleanup-pending sandbox))
          (should (file-directory-p (ende-sandbox-base sandbox)))
          (funcall startup 0 "" "" nil nil nil)
          (should (= calls 1))
          (setf (ende-sandbox-container sandbox) nil)
          (funcall remove t)
          (ende-test--wait-for
           (lambda () (not (file-exists-p (ende-sandbox-base sandbox)))))
          (should-not (ende-sandbox-for-owner owner)))
      (setf (ende-sandbox-container sandbox) nil)
      (ende-test--sandbox-cleanup-owner owner)
      (delete-directory root t))))

(ert-deftest ende-test/sandbox-startup-failure-preserves-diagnostics-in-json ()
  (dolist (removed '(t nil))
    (let* ((root (make-temp-file "ende-sandbox-startup-json-" t))
           (owner (cl-incf ende-test--sandbox-owner))
           (sandbox (ende-test--sandbox-fixture owner root nil))
           (configuration (ende-test--sandbox-config root ende-test--sandbox-pin))
           (startup-callback nil)
           (cleanup-callback nil)
           (response nil)
           (ende-tools--execution-owner owner))
      (unwind-protect
          (cl-letf (((symbol-function 'ende-sandbox--run-container-argv)
                     (lambda (_sandbox _name) '("podman" "run")))
                    ((symbol-function 'ende-sandbox--spawn)
                     (lambda (_sandbox _argv _timeout callback)
                       (setq startup-callback callback)))
                    ((symbol-function 'ende-sandbox--remove-container)
                     (lambda (_sandbox callback)
                       (setq cleanup-callback callback)))
                    ((symbol-function 'ende-sandbox--exec)
                     (lambda (&rest _args)
                       (ert-fail "command must not run after startup failure"))))
            (ende-tools-call-async
             (list :id "startup-failure" :name "run_sandbox_command"
                   :arguments "{\"command\":\"pwd\"}")
             configuration
             (lambda (value) (setq response value)))
            (should (functionp startup-callback))
            (funcall startup-callback
                     125 "" "Error: original Podman failure\n" nil nil nil)
            (should (functionp cleanup-callback))
            (should-not response)
            (when removed (setf (ende-sandbox-container sandbox) nil))
            (funcall cleanup-callback removed)
            (when removed (ende-test--sandbox-wait-clean (list owner)))
            (let ((decoded (ende-protocol-json-read-string response)))
              (should (eq (ende-protocol-json-get "ok" decoded) :false))
              (should
               (equal (ende-protocol-json-get "error" decoded)
                      (concat "sandbox could not be started: "
                              "Podman exited with status 125\nPodman stderr:\n"
                              "Error: original Podman failure\n"))))
            (if removed
                (progn
                  (should-not (ende-sandbox-for-owner owner))
                  (should-not (file-exists-p (ende-sandbox-base sandbox))))
              (should (eq sandbox (ende-sandbox-for-owner owner)))
              (should (ende-sandbox-restart-required sandbox))))
        (setf (ende-sandbox-container sandbox) nil)
        (ende-sandbox--dispose sandbox)
        (ende-test--sandbox-wait-clean (list owner))
        (delete-directory root t)))))

(ert-deftest ende-test/sandbox-startup-preserves-immediate-launch-error ()
  (let ((sandbox (ende-sandbox--create :owner 1))
        (cleanup-callback nil)
        (failure nil))
    (cl-letf (((symbol-function 'ende-sandbox--run-container-argv)
               (lambda (_sandbox _name) '("podman" "run")))
              ((symbol-function 'ende-sandbox--spawn)
               (lambda (&rest _args) (error "Podman executable: permission denied")))
              ((symbol-function 'ende-sandbox--remove-container)
               (lambda (_sandbox callback) (setq cleanup-callback callback))))
      (ende-sandbox--start-container
       sandbox "pwd" "." 30
       (lambda (result error)
         (should-not result)
         (setq failure error)))
      (should (functionp cleanup-callback))
      (should-not failure)
      (funcall cleanup-callback nil)
      (should (equal failure
                     (concat "sandbox could not be started: "
                             "Podman executable: permission denied")))
      (should (ende-sandbox-restart-required sandbox)))))

(ert-deftest ende-test/sandbox-inline-preview-leaf-recovers-escaped-output ()
  (ende-test--with-project (root)
    (ende-test--with-capture-job (leaf)
      (let ((config (ende-test--sandbox-config root ende-test--sandbox-pin))
            (json-encoding-pretty-print t) (stderr "warning\n") pending call)
        (setf (ende-job-access-policy leaf) config)
        (cl-letf (((symbol-function 'ende-sandbox-for-owner) (lambda (_) 'ready))
                  ((symbol-function 'ende-sandbox-run-command)
                   (lambda (_sandbox _command _cwd _timeout done _register _prepare &optional _max) (setq pending done))))
          (cl-labels ((text (n) (concat "head😀\"\n" (make-string (/ n 2) ?x) "hidden"
                                        (make-string (- n (/ n 2)) ?y) "\\雪tail"))
                      (run (stdout)
                        (setq pending nil call (ende-agent--startup-call
                                                leaf '(:name "run_sandbox_command" :arguments "{\"command\":\"git ls-files\"}")))
                        (let (wire)
                          (ende-agent--execute-tool leaf call config #'ende-tools-call-async (lambda (v) (setq wire v)))
                          (should pending) (should-not wire)
                          (let ((ende-tools--execution-owner nil))
                            (funcall pending (ende-sandbox--result 0 stdout stderr nil nil) nil))
                          (ende-agent--startup-observation leaf call wire)
                          wire)))
            (let* ((room (- 8192 (string-bytes (run (text 0)))))
                   (exact (run (text room)))
                   (full (plist-get (json-parse-string exact :object-type 'plist) :result))
                   (stdout (text (1+ room))) (wire (run stdout))
                   (result (plist-get (json-parse-string wire :object-type 'plist) :result))
                   (receipt (plist-get result :evidence)) (id (plist-get receipt :id))
                   (preview (plist-get result :stdout)) (view (ende-render-tool-response "run_sandbox_command" wire)))
              (should (= (string-bytes exact) 8192))
              (should (equal (plist-get full :stdout) (text room))) (should-not (plist-get full :evidence))
              (should (<= (string-bytes wire) 8192))
              (should (eq (plist-get result :stdout_truncated) t))
              (should (string-prefix-p "head😀\"\n" preview)) (should (string-suffix-p "\\雪tail" preview))
              (should-not (string-search "hidden" preview)) (should (equal (plist-get result :stderr) stderr))
              (should (equal id (plist-get call :evidence-id)))
              (should (string-search id (plist-get view :summary))) (should (string-search preview (plist-get view :body)))
              (should (= (length (ende-evidence-owned-items leaf)) 3))
              (should (eq (plist-get (aref (plist-get receipt :streams) 0) :clipped) :false))
              (let* ((args (list :id id :stream "stdout" :query "hidden" :count 6))
                     (page (plist-get (ende-tool-call 'read_evidence args nil config) :result)))
                (should (equal (plist-get page :content) "hidden"))
                (should (= (plist-get page :length) (length stdout))))
              (let (reply)
                (setq pending nil)
                (ende-tool-call-async 'run_sandbox_command '(:command "true" :destination (:type "evidence"))
                                      root config (lambda (v) (setq reply v)))
                (should (plist-get reply :error)) (should-not pending)))))))))

(ert-deftest ende-test/sandbox-inline-preview-only-on-current-readable-success ()
  (ende-test--with-project (root)
    (ende-test--with-capture-job (job)
      (let* ((text (make-string 9000 ?x)) (success (ende-sandbox--result 0 text "" nil nil))
             (args '(:command "make check")) (policy (ende-job-access-policy job)) pending limit)
        (cl-letf (((symbol-function 'ende-sandbox-for-owner) (lambda (_) 'ready))
                  ((symbol-function 'ende-sandbox-run-command)
                   (lambda (_sandbox _command _cwd _timeout done _register _prepare &optional max)
                     (setq pending done limit max))))
          (dolist (scenario '(cancelled stale failed nonwork ungranted explicit))
            (let ((request (if (eq scenario 'explicit) (append args '(:destination (:type "evidence" :max_chars 9100))) args))
                  replies)
              (setf (ende-job-request-phase job) (if (eq scenario 'nonwork) 'compact 'work)
                    (ende-job-access-policy job) (unless (eq scenario 'ungranted) policy))
              (setq pending nil)
              (ende-tool-call-async 'run_sandbox_command request root nil (lambda (reply) (push reply replies)))
              (should pending) (should-not replies)
              (should (equal limit (and (eq scenario 'explicit) 9100)))
              (pcase scenario
                ('cancelled (funcall pending nil "command cancelled"))
                ('stale (setf (ende-job-execution-generation job) 1) (funcall pending success nil))
                ('failed (funcall pending (ende-sandbox--result 7 "" text nil nil) nil))
                (_ (funcall pending success nil)))
              (funcall pending success nil)
              (should (length= replies 1))
              (let ((result (plist-get (car replies) :result)))
                (pcase scenario
                  ((or 'cancelled 'stale) (should-not (plist-get (car replies) :ok)))
                  ('failed (should (equal (plist-get result :stderr) text)))
                  ((or 'nonwork 'ungranted) (should (equal result success)))
                  ('explicit (should (plist-get result :evidence)) (should-not (plist-member result :stdout))))
                (should (= (length (ende-evidence-owned-items job)) (if (eq scenario 'explicit) 1 0)))))))))))

(ert-deftest ende-test/sandbox-inline-preview-includes-candidate-receipt ()
  (ende-test--with-project (root)
    (ende-test--with-capture-job (job (cl-incf ende-test--sandbox-owner))
      (let* ((owner (ende-job-id job)) (config (ende-test--sandbox-config root ende-test--sandbox-pin))
             (store (ende-sandbox-store owner root)) (id (ende-snapshot-save store "cs" '("base")))
             (args (list :command "build" :changesets (vector id))) cancel wire
             (ende-tools--register-cancellation-function (lambda (fn) (setq cancel fn))))
        (setf (ende-job-family job) (ende--make-job-family :root job :swarm (make-hash-table :test #'eq)))
        (unwind-protect
            (cl-letf (((symbol-function 'ende-sandbox-create)
                       (lambda (number directory _image _args temporary)
                         (should temporary)
                         (let ((sandbox (ende-test--sandbox-fixture number directory nil)))
                           (remhash number ende-sandbox--by-owner)
                           (push sandbox ende-sandbox--temporary) sandbox)))
                      ((symbol-function 'ende-sandbox--ensure-container)
                       (lambda (_sandbox _command _cwd _timeout done)
                         (funcall done (ende-sandbox--result 0 "built" (make-string 65536 ?雪) nil t) nil))))
              (ende-tools-call-async (list :id "test" :name "run_sandbox_command" :arguments (json-encode args))
                                     config (lambda (v) (setq wire v)))
              (ende-test--wait-for (lambda () wire) :timeout 10)
              (should-not cancel) (should (<= (string-bytes wire) 8192))
              (let* ((result (plist-get (json-parse-string wire :object-type 'plist) :result))
                     (record (ende-snapshot-load store "candidate" (plist-get result :snapshot)))
                     (evidence (plist-get result :evidence)))
                (should (equal (plist-get result :verification) "verified"))
                (should (equal (plist-get result :changesets) (vector id)))
                (should (equal (plist-get result :base) (plist-get record :base)))
                (should (equal (plist-get result :stdout) "built"))
                (should (equal (aref (plist-get evidence :streams) 1) '(:name "stderr" :length 65536 :clipped t)))
                (should (equal (plist-get (ende-test--read-capture job (plist-get evidence :id) :stream "stderr" :start 65535)
                                          :content) "雪"))))
          (when cancel (funcall cancel))
          (ende-test--sandbox-cleanup-owner owner))))))

(ert-deftest ende-test/run-sandbox-command-json-keeps-outer-success-for-failing-process ()
  (let* ((root (make-temp-file "ende-run-sandbox-command-json-" t))
         (owner (cl-incf ende-test--sandbox-owner))
         (workspace (make-temp-file "ende-run-sandbox-command-workspace-" t))
         (configuration
          (ende-test--sandbox-config-forms
           root
           '((resource project (include "**"))
             (tools run_sandbox_command)
             (set-tool-resources run_sandbox_command :resources project))
           ende-test--sandbox-pin))
         (sandbox (ende-sandbox--create
                   :owner owner :root root :workspace workspace))
         (response nil)
         (ende-tools--execution-owner owner))
    (unwind-protect
        (progn
          (puthash owner sandbox ende-sandbox--by-owner)
          (cl-letf (((symbol-function 'ende-sandbox-run-command)
                     (lambda (_sandbox _command _cwd _timeout callback _register _prepare)
                       (funcall callback
                                '(:exit_code 9 :process_ok nil :stdout ""
                                  :stderr "" :stdout_truncated :json-false
                                  :stderr_truncated :json-false)
                                nil))))
            (ende-tools-call-async
             (list :id "run-sandbox-command" :name "run_sandbox_command"
                   :arguments "{\"command\":\"exit 9\"}")
             configuration
             (lambda (value) (setq response value))))
          (let* ((decoded (ende-protocol-json-read-string response))
                 (result (ende-protocol-json-get "result" decoded)))
            (should (eq (ende-protocol-json-get "ok" decoded) t))
            (should (eq (ende-protocol-json-get "process_ok" result) :false))))
      (remhash owner ende-sandbox--by-owner)
      (ende-test--sandbox-cleanup-owner owner)
      (delete-directory workspace t)
      (delete-directory root t))))

(ert-deftest ende-test/sandbox-sync-does-not-bypass-run-sandbox-command-scope ()
  (let* ((root (make-temp-file "ende-sandbox-sync-scope-" t))
         (source (expand-file-name "src/main.el" root))
         (secret (expand-file-name "private/secret.el" root))
         (owner (cl-incf ende-test--sandbox-owner))
         (sandbox nil))
    (unwind-protect
        (progn
          (make-directory (file-name-directory source) t)
          (make-directory (file-name-directory secret) t)
          (with-temp-file source (insert "source\n"))
          (with-temp-file secret (insert "secret A\n"))
          (let* ((configuration
                  (ende-test--sandbox-config-forms
                   root
                   '((resource source (include "src/**"))
                     (resource editable (include "private/**"))
                     (tools run_sandbox_command edit_file)
                     (set-tool-resources run_sandbox_command :resources source)
                     (set-tool-resources edit_file :resources editable))
                    ende-test--sandbox-pin))
                 (ende-tools--execution-owner owner))
            (setq sandbox
                  (ende-test--sandbox-fixture owner root (list source)))
            (let ((edited
                   (ende-test--tool-call
                    'edit_file
                    (list :path "private/secret.el"
                          :edits (list (ende-test--anchor-edit
                                        "secret A" "replace" "secret B")))
                    root configuration)))
              (should (plist-get edited :ok)))
            (should (eq sandbox (ende-sandbox-for-owner owner)))
            (should-not
             (file-exists-p
              (ende-test--sandbox-workspace sandbox "private/secret.el")))
            (should (equal
                      (with-temp-buffer
                        (insert-file-contents secret)
                        (buffer-string))
                     "secret B\n"))))
      (ende-test--sandbox-cleanup-owner owner)
      (delete-directory root t))))

(ert-deftest ende-test/unresourced-sandbox-does-not-sync-project-mutations ()
  (let* ((root (make-temp-file "ende-sandbox-unresourced-sync-" t))
         (source (expand-file-name "src/main.el" root))
         (owner (cl-incf ende-test--sandbox-owner))
         (sandbox nil))
    (unwind-protect
        (progn
          (make-directory (file-name-directory source) t)
          (with-temp-file source (insert "before\n"))
          (let* ((configuration
                  (ende-test--sandbox-config-forms
                   root
                   '((resource editable (include "src/**"))
                     (tools run_sandbox_command edit_file)
                     (set-tool-resources edit_file :resources editable))
                   ende-test--sandbox-pin))
                 (ende-tools--execution-owner owner))
            (setq sandbox (ende-test--sandbox-fixture owner root nil))
            (let (edited nested)
              (ende-tool-call-async
               'edit_file
               (list :path "src/main.el"
                     :edits (list (ende-test--anchor-edit
                                   "before" "replace" "after")))
               root configuration
               (lambda (result)
                 (setq edited result)
                 (let ((ende-tools--execution-owner nil))
                   (setq nested
                         (ende-tool-call
                          'edit_file
                          (list :path "src/main.el"
                                :edits (list (ende-test--anchor-edit
                                              "after" "replace" "final")))
                          root configuration)))))
              (should (plist-get edited :ok))
              (should (plist-get nested :ok))
              (should-not (gethash (ende-project-normalize-root root)
                                   ende-tools--mutation-locks)))
            (should (equal
                     (with-temp-buffer
                       (insert-file-contents source)
                       (buffer-string))
                     "final\n"))
            (should-not
             (file-exists-p
              (ende-test--sandbox-workspace sandbox "src/main.el")))))
      (ende-test--sandbox-cleanup-owner owner)
      (delete-directory root t))))

(ert-deftest ende-test/sandbox-copy-back-rechecks-destination-and-symlinks ()
  :tags '(integration)
  (let* ((root nil)
         (owner (cl-incf ende-test--sandbox-owner))
         (sandbox nil)
         (image ende-test--sandbox-pin))
    (unless (ende-test--sandbox-workspace-ready-p)
      (ert-skip "rootless Podman and a writable /dev/shm are required"))
    (setq root (make-temp-file "ende-sandbox-copy-" t))
    (unwind-protect
        (progn
          (ende-test--sandbox-make-project root)
          (let ((configuration (ende-test--sandbox-config root image)))
            (setq sandbox (ende-test--sandbox-create owner root image nil))
            (ende-tools--write-private-bytes
             (ende-test--sandbox-workspace sandbox "generated.bin")
             (unibyte-string 0 1 127 128 255))
            (let* ((ende-tools--execution-owner owner)
                   (copied (ende-test--tool-call
                            "copy_from_sandbox"
                            '(("source" . "generated.bin")
                              ("destination" . "out/generated.bin"))
                            root configuration))
                   (denied (ende-test--tool-call
                            "copy_from_sandbox"
                            '(("source" . "generated.bin")
                              ("destination" . "public/main.c"))
                            root configuration)))
              (should (plist-get copied :ok))
              (should-not (plist-get denied :ok))
              (should (string-match-p "not authorized"
                                      (plist-get denied :error)))
              (should (equal
                       (ende-tools--literal-file-bytes
                        (expand-file-name "out/generated.bin" root))
                       (unibyte-string 0 1 127 128 255)))
              (should (equal
                       (with-temp-buffer
                         (insert-file-contents
                          (expand-file-name "public/main.c" root))
                         (buffer-string))
                       "int main(void) { return 23; }\n")))
            (make-symbolic-link "/etc/passwd"
                                (ende-test--sandbox-workspace sandbox "leak"))
            (let* ((ende-tools--execution-owner owner)
                   (denied (ende-test--tool-call
                            "copy_from_sandbox"
                            '(("source" . "leak")
                              ("destination" . "out/leak"))
                            root configuration)))
              (should-not (plist-get denied :ok))
              (should (string-match-p "symlinks"
                                      (plist-get denied :error)))
              (should-not (file-exists-p (expand-file-name "out/leak" root)))))
          (let ((base (ende-sandbox-base sandbox)))
            (ende-sandbox--job-event
             (ende--make-job :id owner) '(:type :settled))
            (ende-test--sandbox-wait-clean (list owner))
            (should-not (ende-sandbox-for-owner owner))
            (should-not (file-exists-p base)))
          (setq sandbox nil))
      (when sandbox
        (ende-test--sandbox-cleanup-owner owner))
      (delete-directory root t))))

(ert-deftest ende-test/sandbox-cwd-rejects-absolute-escaping-and-symlink-paths ()
  :tags '(integration)
  (let* ((root nil)
         (owner (cl-incf ende-test--sandbox-owner))
         (sandbox nil))
    (unless (ende-test--sandbox-workspace-ready-p)
      (ert-skip "rootless Podman and a writable /dev/shm are required"))
    (setq root (make-temp-file "ende-sandbox-cwd-" t))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "subdir" root))
          (setq sandbox (ende-test--sandbox-create
                         owner root ende-test--sandbox-pin nil))
          (make-directory
           (ende-test--sandbox-workspace sandbox "subdir"))
          (should (equal (ende-sandbox--cwd sandbox ".") "/workspace"))
          (should (equal (ende-sandbox--cwd sandbox "subdir")
                         "/workspace/subdir"))
          (should-error (ende-sandbox--cwd sandbox "/etc"))
          (should-error (ende-sandbox--cwd sandbox "../outside"))
          (make-symbolic-link "/etc"
                              (ende-test--sandbox-workspace sandbox "escape"))
          (should-error (ende-sandbox--cwd sandbox "escape")))
      (when sandbox
        (ende-test--sandbox-cleanup-owner owner))
      (delete-directory root t))))

(ert-deftest ende-test/sandbox-persistent-podman-commands-and-job-cleanup ()
  :tags '(integration)
  (let* ((image (ende-test--sandbox-image))
         (root nil)
         (owner-one (cl-incf ende-test--sandbox-owner))
         (owner-two (cl-incf ende-test--sandbox-owner))
         (containers nil))
    (unless image
      (ert-skip "rootless Podman and a local digest-pinned image are required"))
    (setq root (make-temp-file "ende-sandbox-podman-" t))
    (unwind-protect
        (progn
          (ende-test--sandbox-make-project root)
          (let ((configuration (ende-test--sandbox-config
                                root image '(podman-args "--env=ENDE_MARKER=two words"))))
            (ende-test--with-capture-job (job owner-one)
              (let* ((result (ende-test--sandbox-run
                              '(:command "printf 'done\\n'; (yes x | head -c 70100; printf 'sandbox-tail%d' 37; yes x | head -c 12000) >&2; exit 9"
                                :destination (:type "evidence" :max_chars 80000))
                              root configuration owner-one))
                     (evidence (plist-get result :evidence))
                     (streams (plist-get evidence :streams)))
                (should (= (plist-get result :exit_code) 9))
                (should (equal (aref streams 0) '(:name "stdout" :length 5 :clipped nil)))
                (should (equal (aref streams 1) '(:name "stderr" :length 80000 :clipped t)))
                (should-not (plist-member result :stderr))
                (should (equal (plist-get (ende-test--read-capture job (plist-get evidence :id) :stream "stderr"
                                                                  :start 70000 :query "sandbox-tail37" :count 14) :content)
                               "sandbox-tail37"))))
            (let ((result
                   (ende-test--sandbox-run
                    '(("command" . "printf 'out'; printf 'err' >&2; exit 7"))
                    root configuration owner-one)))
              (should (= (plist-get result :exit_code) 7))
              (should-not (plist-get result :process_ok))
              (should (equal (plist-get result :stdout) "out"))
              (should (equal
                       (ende-test--sandbox-command-stderr
                        (plist-get result :stderr))
                       "err")))
            (let ((result
                   (ende-test--sandbox-run
                    '(("command" . "mkdir -p public/build && printf built > public/build/result"))
                    root configuration owner-one)))
              (should (= (plist-get result :exit_code) 0))
              (should (plist-get result :process_ok)))
            (let ((result
                   (ende-test--sandbox-run
                    '(("command" . "cat public/build/result"))
                    root configuration owner-one)))
              (should (equal (plist-get result :stdout) "built")))
            (let ((result
                   (ende-test--sandbox-run
                    '(("command" . "yes x | head -c 100000"))
                    root configuration owner-one)))
              (should (= (length (plist-get result :stdout))
                         ende-sandbox--output-limit))
              (should (eq (plist-get result :stdout_truncated) t)))
            (let ((result
                   (ende-test--sandbox-run
                    '(("command" . "yes x | head -c 100000 >&2"))
                    root configuration owner-one)))
              (should (= (length (plist-get result :stderr))
                         ende-sandbox--output-limit))
              (should (eq (plist-get result :stderr_truncated) t)))
            (let ((bad-cwd
                   (ende-test--sandbox-call
                    "run_sandbox_command"
                    '(("command" . "pwd") ("cwd" . "../outside"))
                    root configuration owner-one)))
              (should-not (plist-get bad-cwd :ok))
              (should (string-match-p "escape"
                                      (plist-get bad-cwd :error))))
            (let ((timed
                   (ende-test--sandbox-run
                    `(("command" . ,(format
                                     "printf '%%s' \"$ENDE_MARKER\" > public/timeout.txt; printf root > /tmp/ende-%d; sleep 10"
                                     owner-one))
                      ("timeout" . 1))
                    root configuration owner-one)))
              (should (= (plist-get timed :exit_code) 124)))
            (let ((restarted
                   (ende-test--sandbox-run
                    `(("command" . ,(format
                                     "cat public/timeout.txt; printf '|%%s' \"$ENDE_MARKER\"; test ! -e /tmp/ende-%d"
                                     owner-one)))
                    root configuration owner-one)))
              (should (= (plist-get restarted :exit_code) 0))
              (should (equal (plist-get restarted :stdout) "two words|two words")))
            (let ((isolated
                   (ende-test--sandbox-run
                    '(("command" . "test ! -e public/build/result && cat public/main.c"))
                    root configuration owner-two)))
              (should (= (plist-get isolated :exit_code) 0))
              (should (equal (plist-get isolated :stdout)
                             "int main(void) { return 23; }\n")))
            (should (equal
                     (with-temp-buffer
                       (insert-file-contents
                        (expand-file-name "public/main.c" root))
                       (buffer-string))
                     "int main(void) { return 23; }\n")))
          (dolist (owner (list owner-one owner-two))
            (let ((sandbox (ende-sandbox-for-owner owner)))
              (should sandbox)
              (push (cons (ende-sandbox-container sandbox)
                          (ende-sandbox-base sandbox))
                    containers)
              (ende-sandbox--job-event
               (ende--make-job :id owner) '(:type :settled)))
            (ende-test--sandbox-cleanup-owner owner))
          (ende-test--sandbox-wait-clean (list owner-one owner-two))
          (dolist (entry containers)
            (should-not (file-exists-p (cdr entry)))
            (with-temp-buffer
              (should-not
               (zerop (call-process "podman" nil t nil "container" "exists"
                                    (car entry)))))))
      (dolist (owner (list owner-one owner-two))
        (ende-test--sandbox-cleanup-owner owner))
      (ende-test--sandbox-wait-clean (list owner-one owner-two))
      (delete-directory root t))))

(ert-deftest ende-test/sandbox-podman-host-edit-sync-preserves-artifacts ()
  :tags '(integration)
  (let* ((image (ende-test--sandbox-image))
         (root nil)
         (owner (cl-incf ende-test--sandbox-owner)))
    (unless image
      (ert-skip "rootless Podman and a local digest-pinned image are required"))
    (setq root (make-temp-file "ende-sandbox-sync-" t))
    (unwind-protect
        (progn
          (ende-test--sandbox-make-project root)
          (let* ((configuration (ende-test--sandbox-config root image))
                 (setup (ende-test--sandbox-run
                         '(("command" . "printf sandbox-only > public/main.c; printf 'keep through sync\\n' > agent-only.log"))
                         root configuration owner)))
            (should (= (plist-get setup :exit_code) 0))
            (let* ((sandbox (ende-sandbox-for-owner owner))
                   (container (ende-sandbox-container sandbox))
                   (artifact (ende-test--sandbox-workspace sandbox "agent-only.log"))
                   (edited (ende-test--sandbox-call
                            "edit_file"
                            (list :path "public/main.c"
                                  :edits (list (ende-test--anchor-edit
                                                "return 23" "replace" "return 42")))
                            root configuration owner)))
              (should (plist-get edited :ok))
              ;; Check survival before another command could start a replacement.
              (unless (eq sandbox (ende-sandbox-for-owner owner))
                (ert-skip
                 "this Podman runtime cannot pause containers for workspace synchronization"))
              (should (equal container (ende-sandbox-container sandbox)))
              (let ((updated (ende-test--sandbox-run
                              '(("command" . "cat public/main.c"))
                              root configuration owner)))
                (should (= (plist-get updated :exit_code) 0))
                (should (equal (plist-get updated :stdout)
                               "int main(void) { return 42; }\n")))
              (should (equal (with-temp-buffer
                               (insert-file-contents artifact)
                               (buffer-string))
                             "keep through sync\n"))
              (should (equal (with-temp-buffer
                               (insert-file-contents
                                (expand-file-name "public/main.c" root))
                               (buffer-string))
                             "int main(void) { return 42; }\n")))))
      (ende-test--sandbox-cleanup-owner owner)
      (delete-directory root t))))

(ert-deftest ende-test/sandbox-start-failure-does-not-touch-project-files ()
  :tags '(integration)
  (let* ((available (ende-test--sandbox-image))
         (root nil)
         (owner (cl-incf ende-test--sandbox-owner)))
    (unless available
      (ert-skip "rootless Podman and a local digest-pinned image are required"))
    (setq root (make-temp-file "ende-sandbox-start-failure-" t))
    (unwind-protect
        (progn
          (ende-test--sandbox-make-project root)
          (let* ((missing-image
                  (concat (format "localhost/ende-missing-%d" owner)
                          "@sha256:" (make-string 64 ?f)))
                 (configuration
                  (ende-test--sandbox-config root missing-image))
                 (result
                  (ende-test--sandbox-call
                   "run_sandbox_command" '(("command" . "touch public/changed"))
                   root configuration owner)))
            (should-not (plist-get result :ok))
            (should-not (ende-sandbox-for-owner owner))
            (should-not
             (zerop (call-process "podman" nil nil nil "image" "exists"
                                  missing-image)))
            (should-not (file-exists-p
                         (expand-file-name "public/changed" root)))
            (should (equal
                     (with-temp-buffer
                       (insert-file-contents
                        (expand-file-name "public/main.c" root))
                       (buffer-string))
                     "int main(void) { return 23; }\n"))))
      (ende-test--sandbox-cleanup-owner owner)
      (when root
        (delete-directory root t)))))

(ert-deftest ende-test/sandbox-compiles-and-runs-across-command-calls ()
  :tags '(integration)
  (let* ((image (ende-test--sandbox-image))
         (root nil)
         (owner (cl-incf ende-test--sandbox-owner)))
    (unless image
      (ert-skip "rootless Podman and a local digest-pinned image are required"))
    (setq root (make-temp-file "ende-sandbox-compile-" t))
    (unwind-protect
        (progn
          (ende-test--sandbox-make-project root)
          (let* ((configuration (ende-test--sandbox-config root image))
                 (compiler
                  (ende-test--sandbox-run
                   '(("command" . "command -v cc"))
                   root configuration owner)))
            (unless (= (plist-get compiler :exit_code) 0)
              (ert-skip "the local test image has no C compiler"))
            (let ((compiled
                   (ende-test--sandbox-run
                    '(("command" . "cc public/main.c -o public/program"))
                    root configuration owner)))
              (should (= (plist-get compiled :exit_code) 0)))
            (let ((executed
                   (ende-test--sandbox-run
                    '(("command" . "./public/program"))
                    root configuration owner)))
              (should (= (plist-get executed :exit_code) 23)))))
      (ende-test--sandbox-cleanup-owner owner)
      (delete-directory root t))))

(provide 'ende-sandbox-test)

;;; ende-sandbox-test.el ends here
