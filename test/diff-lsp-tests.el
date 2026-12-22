;;; diff-lsp-tests.el --- Tests for diff-lsp -*- lexical-binding: t; -*-

;;; Commentary:

;; See the README for how to run them.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'lsp-mode)

(defvar evil-motion-state-map (make-sparse-keymap))
(define-derived-mode my-code-review-mode fundamental-mode "Code Review")
(load (expand-file-name "../diff-lsp.el" (file-name-directory load-file-name)) nil t)

(defmacro diff-lsp-tests--with-project (dir &rest body)
  "Run BODY with DIR bound to a temporary directory that is the project's root."
  (declare (indent 1))
  `(let ((,dir (file-name-as-directory (make-temp-file "diff-lsp-test" t))))
     (unwind-protect
         (cl-letf (((symbol-function 'projectile-project-root) (lambda (&rest _) ,dir)))
           ,@body)
       (delete-directory ,dir t))))

(defun diff-lsp-tests--root (text)
  "The root a review buffer holding TEXT is given."
  (with-temp-buffer
    (insert text)
    (my-code-review-mode)
    (diff-lsp--calculate-root (lambda (&rest _) 'original))))

(defun diff-lsp-tests--workspace (server-id &rest buffers)
  "A workspace of the SERVER-ID client, open in BUFFERS."
  (make-lsp--workspace :client (make-lsp--client :server-id server-id)
                       :buffers buffers))

(defmacro diff-lsp-tests--with-session (workspaces stopped &rest body)
  "Run BODY in a session of WORKSPACES, collecting the ones shut down in STOPPED."
  (declare (indent 2))
  `(let ((session (make-lsp-session))
         (,stopped nil))
     (setf (lsp-session-folder->servers session) (make-hash-table :test 'equal))
     (cl-loop for workspace in ,workspaces for i from 0
              do (puthash (format "/%d" i) (list workspace)
                          (lsp-session-folder->servers session)))
     (cl-letf (((symbol-function 'lsp-session) (lambda () session))
               ((symbol-function 'lsp-notify) #'ignore)
               ((symbol-function 'lsp--text-document-identifier) #'ignore)
               ((symbol-function 'lsp-workspace-shutdown)
                (lambda (workspace) (push workspace ,stopped))))
       ,@body)))

(ert-deftest diff-lsp-test-root-is-the-worktree ()
  "Two PRs of a project are rooted at their own worktrees."
  (diff-lsp-tests--with-project dir
    (dolist (name '("one" "two"))
      (let ((worktree (expand-file-name name dir)))
        (make-directory worktree)
        (should (equal worktree
                       (diff-lsp-tests--root
                        (format "Title: #1: x\nWorktree: %s\n\nWorktree: %s\n"
                                worktree dir))))))))

(ert-deftest diff-lsp-test-root-falls-back-to-the-project ()
  (diff-lsp-tests--with-project dir
    (dolist (text (list "Title: #1: x\n" "Worktree: \nURL: x\n" "Worktree: null\n"
                        "Worktree: /ssh:nowhere:/tmp\n"
                        (format "Worktree: %sgone\n" dir)))
      (should (equal dir (diff-lsp-tests--root text))))))

(ert-deftest diff-lsp-test-root-of-other-buffers-is-untouched ()
  (with-temp-buffer
    (should (eq 'original (diff-lsp--calculate-root (lambda (&rest _) 'original))))))

(ert-deftest diff-lsp-test-close-stops-an-unused-server ()
  "Closing a buffer stops the server it was the last on, and no other."
  (let ((other (generate-new-buffer "other")))
    (unwind-protect
        (with-temp-buffer
          (my-code-review-mode)
          (let ((last (diff-lsp-tests--workspace 'diff-lsp (current-buffer)))
                (shared (diff-lsp-tests--workspace 'diff-lsp (current-buffer) other))
                (python (diff-lsp-tests--workspace 'pylsp)))
            (diff-lsp-tests--with-session (list last shared python) stopped
              (diff-lsp--text-document-did-close #'ignore)
              (should (equal stopped (list last)))
              (should (equal (lsp--workspace-buffers shared) (list other))))))
      (kill-buffer other))))

(ert-deftest diff-lsp-test-close-keeps-servers-when-asked ()
  (with-temp-buffer
    (my-code-review-mode)
    (let ((workspace (diff-lsp-tests--workspace 'diff-lsp (current-buffer))))
      (diff-lsp-tests--with-session (list workspace) stopped
        (diff-lsp--text-document-did-close #'ignore t)
        (should-not stopped)
        (let ((diff-lsp-keep-workspace-alive t))
          (diff-lsp--text-document-did-close #'ignore))
        (should-not stopped)))))

(ert-deftest diff-lsp-test-moving-to-another-server-leaves-the-old-one ()
  "A buffer that connects to its worktree's server lets go of the project's."
  (with-temp-buffer
    (my-code-review-mode)
    (let ((old (diff-lsp-tests--workspace 'diff-lsp (current-buffer)))
          (new (diff-lsp-tests--workspace 'diff-lsp (current-buffer))))
      (diff-lsp-tests--with-session (list old new) stopped
        ;; Between a redraw and `lsp' the buffer has no workspaces: keep both.
        (diff-lsp--leave-other-workspaces)
        (should-not stopped)
        (setq lsp--buffer-workspaces (list new))
        (diff-lsp--leave-other-workspaces)
        (should (equal stopped (list old)))
        (should (equal (lsp--workspace-buffers new) (list (current-buffer))))))))

(provide 'diff-lsp-tests)
;;; diff-lsp-tests.el ends here
