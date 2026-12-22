;;; diff-lsp.el --- A package for configuring & using diff-lsp -*- lexical-binding: t; -*-

;; Copyright (C) 2024 Chris Hipple

;; Author: Chris Hipple (github.com/C-Hipple)
;; Keywords: lisp
;; Version: 0.0.20

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; diff-lsp https://github.com/C-Hipple/diff-lsp is a language server which is
;; a middleware language server enabling multiple servers to provide diagnostics
;; to all of the hunks in diffs.

;;; Code:

(require 'cl-lib)
(require 'seq)

;; lsp-mode is loaded by the user's config, not by this package.
(defvar lsp--buffer-workspaces)
(declare-function lsp-session "lsp-mode")
(declare-function lsp-session-folder->servers "lsp-mode")
(declare-function lsp--workspace-client "lsp-mode")
(declare-function lsp--workspace-buffers "lsp-mode")
(declare-function lsp--workspace-shutdown-action "lsp-mode")
(declare-function lsp--client-server-id "lsp-mode")
(declare-function lsp-workspace-shutdown "lsp-mode")

(defvar diff-lsp-tempfile-dir "/tmp/"
  "defines where the tempfiles for diff-lsp are stored.")

(defvar diff-lsp-header-lines 4
  "Fallback number of header lines added to diff-lsp tempfiles.
Used only when the per-tempfile count can't be determined.
Per-tempfile counts are tracked in `diff-lsp--header-lines-cache'.")

(defvar diff-lsp--header-lines-cache (make-hash-table :test 'equal)
  "Cache mapping tempfile path -> number of header lines in that tempfile.
Populated by `diff-lsp--buffer-to-temp-file' when writing, and by
`diff-lsp--header-lines-for' on cache miss by reading the file.")

(defun diff-lsp--count-header-lines-in-file (filename)
  "Count leading header lines in FILENAME.
A header line matches a \"Key: value\" pattern; counting stops at the
first non-matching line."
  (when (file-exists-p filename)
    (with-temp-buffer
      (insert-file-contents filename)
      (goto-char (point-min))
      (let ((count 0))
        (while (looking-at "^[A-Za-z][A-Za-z0-9_-]*: ")
          (setq count (1+ count))
          (forward-line 1))
        count))))

(defun diff-lsp--header-lines-for (filename)
  "Return cached header line count for FILENAME, computing it if absent.
Falls back to `diff-lsp-header-lines' if the file cannot be read.
When called interactively, uses the current buffer's tempfile and
messages the result."
  (interactive (list (diff-lsp--tempfile-name)))
  (let ((count (or (gethash filename diff-lsp--header-lines-cache)
                   (let ((c (diff-lsp--count-header-lines-in-file filename)))
                     (if c
                         (progn (puthash filename c diff-lsp--header-lines-cache) c)
                       diff-lsp-header-lines)))))
    (when (called-interactively-p 'any)
      (message "[diff-lsp] %s -> %d header lines" filename count))
    count))

(defun diff-lsp--invalidate-header-cache (&optional filename)
  "Invalidate header-lines cache for FILENAME, or clear it entirely if nil."
  (interactive)
  (if filename
      (remhash filename diff-lsp--header-lines-cache)
    (clrhash diff-lsp--header-lines-cache)))

(defvar diff-lsp-debug-line-offset nil
  "Set to t to enable debug logging for line offset calculations.")

(defun diff-lsp--tempfile-name ()
  (if (string-suffix-p "/" diff-lsp-tempfile-dir)
      (concat diff-lsp-tempfile-dir "diff_lsp_" (sha1 (buffer-name)))
    (concat diff-lsp-tempfile-dir "/" (sha1 (buffer-name)))))

;; Initial version is just for getting the lsp setup and configured.

(defvar diff-lsp-major-modes
  '(code-review-mode my-code-review-mode)
  "Major modes for which diff-lsp overrides should be applied.
Users can customize this list.")

(defun diff-lsp--valid-buffer ()
  "checks the major mode to see if we should apply diff-lsp overrides"
  (not (null (member major-mode diff-lsp-major-modes))))

(defun diff-lsp--server-command ()
  "Command used to start the diff-lsp server.
Passes this buffer's tempfile as an argument so the server reads the
init params written for this buffer, rather than whichever
/tmp/diff_lsp_* file happens to be the most recent (another session may
have written one in the meantime)."
  (let ((tempfile (and (diff-lsp--valid-buffer) (diff-lsp--tempfile-name))))
    (if (and tempfile (file-exists-p tempfile))
        (list "diff-lsp" tempfile)
      (list "diff-lsp"))))

(defvar diff-lsp-diff-locations "off"
  "The `diffLocations' initialization option sent to diff-lsp.
\"off\" answers definitions and references with source locations only.
diff-lsp's \"both\" and \"prefer\" add locations inside the diff, naming
them by the tempfile's URI and its 1-based line, so Emacs would open the
raw tempfile one line below the target instead of moving in the review.")

(with-eval-after-load 'lsp-mode
  (add-to-list 'lsp-language-id-configuration
               '(diff-test-mode . "diff-lsp"))

  (add-to-list 'lsp-language-id-configuration
               '(magit-status-mode . "diff-lsp"))

  (add-to-list 'lsp-language-id-configuration
               '(code-review-mode . "diff-lsp"))

  (add-to-list 'lsp-language-id-configuration
               '(my-code-review-mode . "diff-lsp"))

  (lsp-register-client
   (make-lsp-client :new-connection (lsp-stdio-connection #'diff-lsp--server-command)
                    :activation-fn (lsp-activate-on "diff-lsp")
                    :initialization-options
                    (lambda () (list :diffLocations diff-lsp-diff-locations))
                    :server-id 'diff-lsp))
  )

(defun diff-lsp--buffer-to-temp-file (filename)
  "Create a tempfile with header lines followed by buffer contents.
Records the header-line count for FILENAME in `diff-lsp--header-lines-cache'."
  (delete-file filename)
  (let* ((contents (buffer-string))
         (current_filename (buffer-name))
         (project_name (projectile-project-name))
         (root (projectile-project-root))
         (buffer-type (replace-regexp-in-string "-mode" "" (prin1-to-string major-mode)))
         ;; Define headers as a list of (key . value) pairs
         (headers `(("Project" . ,current_filename)
                    ("Root" . ,root)
                    ("Buffer" . ,project_name)
                    ("Type" . ,buffer-type)))
         (header-count (length headers)))

    (puthash filename header-count diff-lsp--header-lines-cache)

    (with-temp-buffer
      ;; Insert all headers
      (dolist (header headers)
        (insert (car header) ":" ?\s (cdr header) ?\n))
      ;; Insert actual content
      (insert contents)
      (write-file filename))

    (when diff-lsp-debug-line-offset
      (message "[diff-lsp] Created tempfile %s with %d header lines" filename header-count))))

;; (remove-hook 'code-review-mode-hook 'diff-lsp--buffer-to-temp-file)
;; (add-hook 'code-review-mode-hook 'diff-lsp--buffer-to-temp-file)

;;;###autoload
(defun diff-lsp--tail-logs (pipe-cmd)
  ;; Simple helper to immediately tail the logs when debugging
  (interactive "sPipeCommand:")
  (let ((command "tail -f ~/.diff-lsp.log"))
    (when (not (string= pipe-cmd "")) (setq command (concat command " | " pipe-cmd)))
    (compile command)))

;; f l for files - logs, i guess
(define-key evil-motion-state-map (kbd ",") nil) ;; leader key issues.  Don't care about this one
(define-key evil-motion-state-map (kbd ", f l") 'diff-lsp--tail-logs)

;;;###autoload
(defun diff-lsp-test-offset ()
  "Test and display the line offset calculation at current cursor position.
Run this in a code-review buffer to verify the offset is correct.
Enable diff-lsp-debug-line-offset for more detailed logging."
  (interactive)
  (if (not (diff-lsp--valid-buffer))
      (message "Not in a diff-lsp buffer (code-review-mode or my-code-review-mode)")
    (let* ((emacs-line (line-number-at-pos))
           (header-lines (diff-lsp--header-lines-for (diff-lsp--tempfile-name)))
           ;; Must match diff-lsp--cur-line: diff-lsp expects the 1-based
           ;; tempfile line as position.line, not the LSP-spec 0-based one.
           (sent-line (+ (1- emacs-line) header-lines 1)))
      (message "Emacs line: %d | position.line sent (1-based tempfile): %d | Header lines: %d"
               emacs-line sent-line header-lines)
      (with-current-buffer (get-buffer-create "*diff-lsp-offset-test*")
        (erase-buffer)
        (insert (format "=== Diff-LSP Offset Test ===\n\n"))
        (insert (format "Current Emacs line: %d (1-based)\n" emacs-line))
        (insert (format "position.line sent to diff-lsp: %d (1-based tempfile line)\n\n" sent-line))
        (insert "Tempfile structure (with 4 header lines):\n")
        (insert "  Tempfile line 1: Project: ...\n")
        (insert "  Tempfile line 2: Root: ...\n")
        (insert "  Tempfile line 3: Buffer: ...\n")
        (insert "  Tempfile line 4: Type: ...\n")
        (insert "  Tempfile line 5: <CONTENT LINE 1 = Emacs line 1>\n")
        (insert "  Tempfile line 6: <CONTENT LINE 2 = Emacs line 2>\n")
        (insert "  ...\n\n")
        (insert "diff-lsp keys its line map by 1-based tempfile line numbers\n")
        (insert "and looks position.line up directly, so the sent value is the\n")
        (insert "1-based tempfile line, one more than the LSP-spec 0-based value.\n\n")
        (insert (format "Your cursor is on buffer line %d\n" emacs-line))
        (insert (format "This is tempfile 1-based line %d, which is what we send\n\n" sent-line))
        (insert "If hover/diagnostics are off by one, the tempfile header\n")
        (insert "count is being miscounted. Inspect the tempfile directly or\n")
        (insert "call M-x diff-lsp--invalidate-header-cache and retry.\n\n")
        (insert (format "Detected header lines (cached): %d\n" header-lines))
        (insert (format "Fallback `diff-lsp-header-lines': %d\n" diff-lsp-header-lines))
        (insert "To enable logging: (setq diff-lsp-debug-line-offset t)\n")
        (display-buffer (current-buffer))))))

;;;###autoload
(defun diff-lsp-refresh ()
  (interactive)
  "Calls the refresh custom command on diff-lsp.  you shouldn't actually need this but just to show off the capability"
  (lsp-send-execute-command "refresh"))

;;;###autoload
(defun diff-lsp-check ()
  (interactive)
  "Calls the check custom command on diff-lsp."
  (lsp-send-execute-command "check"))

;;;###autoload
(defun diff-lsp-fetch ()
  (interactive)
  "Calls the fetch custom command on diff-lsp.  you shouldn't actually need this but just to show off the capability"
  (lsp-send-execute-command "fetch"))


;; Columns go to diff-lsp as they are in the buffer: diff-lsp strips the
;; +/- marker, and a delta line-number gutter, from the column itself
;; (`source_position', `delta_marker_width'), so shifting it here as well
;; took the marker off twice and asked about the identifier before point.

;; Below are a series of advice patches which support an LSP client for a buffer not visiting a file.
(defun diff-lsp--entrypoint (orig-fn &rest args)
  "patch function which sets up diff lsp before starting the lsp"
  (when (diff-lsp--valid-buffer)
    (diff-lsp--buffer-to-temp-file (diff-lsp--tempfile-name)))
  (prog1 (apply orig-fn args)
    (when (diff-lsp--valid-buffer)
      (diff-lsp--leave-other-workspaces))))


(defun diff-lsp--lsp-f-same? (orig-fn &rest args)
  "Override for lsp-f-same? which just returns true since we don't have real files to compare"
  (if (diff-lsp--valid-buffer)
      t
    (apply orig-fn args)))



(defun diff-lsp--worktree ()
  "The existing directory this buffer's \"Worktree:\" header names, or nil.
The first such line is the header: the PR's description comes after it."
  (save-excursion
    (save-restriction
      (widen)
      (goto-char (point-min))
      (let ((case-fold-search nil))
        (when (re-search-forward "^Worktree:[ \t]+\\(.*\\)$" nil t)
          (let ((path (string-trim (match-string-no-properties 1))))
            (unless (or (string-empty-p path) (file-remote-p path))
              (let ((dir (expand-file-name path (projectile-project-root))))
                (and (file-directory-p dir) dir)))))))))

(defun diff-lsp--calculate-root (orig-fn &rest args)
  "Root a diff buffer's server at its PR's worktree, else at the project.
lsp-mode shares one server between the buffers with the same root, and
diff-lsp picks the checkout it answers from once, as it starts.  Rooted at
the project, every PR of a repo would be answered from the worktree of the
first one opened."
  (if (diff-lsp--valid-buffer)
      (or (diff-lsp--worktree) (projectile-project-root))
    (apply orig-fn args)))


(defvar diff-lsp-keep-workspace-alive nil
  "Non-nil keeps a diff-lsp server running once its last diff buffer closes.
Each PR with a worktree has a server of its own, with its own language
servers behind it, so by default they are stopped, whatever
`lsp-keep-workspace-alive' says.")

(defun diff-lsp--workspaces ()
  "Every diff-lsp workspace of the lsp session."
  (let ((workspaces nil))
    (maphash (lambda (_folder servers)
               (dolist (workspace servers)
                 (when (eq (lsp--client-server-id (lsp--workspace-client workspace))
                           'diff-lsp)
                   (cl-pushnew workspace workspaces :test #'eq))))
             (lsp-session-folder->servers (lsp-session)))
    workspaces))

(defun diff-lsp--forget-buffer (workspace)
  "Take the current buffer off WORKSPACE's buffers."
  ;; Not `setf' on the accessor: that needs lsp-mode loaded to compile.
  (aset workspace (cl-struct-slot-offset 'lsp--workspace 'buffers)
        (remq (current-buffer) (lsp--workspace-buffers workspace))))

(defun diff-lsp--shutdown-unused-workspaces ()
  "Stop the diff-lsp servers no live buffer uses.
Does nothing when `diff-lsp-keep-workspace-alive' is non-nil."
  (unless diff-lsp-keep-workspace-alive
    (dolist (workspace (diff-lsp--workspaces))
      ;; One already asked to stop stays listed until its process exits.
      (unless (or (lsp--workspace-shutdown-action workspace)
                  (seq-some #'buffer-live-p (lsp--workspace-buffers workspace)))
        (lsp-workspace-shutdown workspace)))))

(defun diff-lsp--leave-other-workspaces ()
  "Leave the diff-lsp workspaces this buffer has moved on from.
A review drawn again once its worktree exists connects to that worktree's
server, while the project's still lists the buffer."
  (when (bound-and-true-p lsp--buffer-workspaces)
    (dolist (workspace (diff-lsp--workspaces))
      (unless (memq workspace lsp--buffer-workspaces)
        (diff-lsp--forget-buffer workspace)))
    (diff-lsp--shutdown-unused-workspaces)))


(defun diff-lsp--client-priority (orig-fn &rest args)
  "Needing this patched suggests I'm missing something in the language setup, probably something in filtering available servers types.  Must be like a nil or something which means that un-assigned but defined server types are eligible for this?"
  (if (diff-lsp--valid-buffer)
      ;; Some really high number.
      10
    (apply orig-fn args)))


(defun diff-lsp--buffer-file-name (orig-fn &rest args)
  (if (diff-lsp--valid-buffer)
      (diff-lsp--tempfile-name)
    (apply orig-fn args)))


(defun diff-lsp--dap--after-open (orig-fn &rest args)
  (if (diff-lsp--valid-buffer)
      (message "Skipping setting up dap for diff-lsp tempfile.")
    (apply orig-fn args)))


(defun diff-lsp--cur-line(orig-fn &rest args)
  "Wrapper which offsets the line to account for the header lines in diff-lsp tempfile.

The tempfile has header lines (4 by default) before content starts.
diff-lsp keys its line map by 1-based tempfile line numbers
\(CodeReviewDiff::self_parse inserts at i + 1) and looks up the incoming
position.line in it directly, so the value we send must be the 1-based
tempfile line — one more than the LSP-spec 0-based value.  The bun
client compensates the same way (its offset is header count + 1).

Formula: emacs_line (1-based) → sent position.line (1-based tempfile)
         sent = (emacs_line - 1) + header_lines + 1
              = emacs_line + header_lines

Example with 4 header lines:
  Emacs line 1 → tempfile line 5 (1-based) → send 5"
  (if (diff-lsp--valid-buffer)
      (let* ((emacs-line (line-number-at-pos))
             (header-lines (diff-lsp--header-lines-for (diff-lsp--tempfile-name)))
             ;; Emacs 1-based cursor line -> 0-based tempfile line
             ;; (+ header-lines), then +1 because diff-lsp's lines_map
             ;; is keyed by 1-based tempfile line numbers.
             (lsp-line (+ (1- emacs-line) header-lines 1)))

        (when diff-lsp-debug-line-offset
          (message "[diff-lsp-offset] Emacs line %d → LSP line %d (header lines: %d)"
                   emacs-line lsp-line header-lines))

        lsp-line)
    (apply orig-fn args)))


(defun diff-lsp--clean-recentf-list ()
  "Remove all diff-lsp tempfiles from the global `recentf-list'.
Matches entries whose filename (basename) begins with \"diff_lsp_\"."
  (when (boundp 'recentf-list)
    (setq recentf-list
          (seq-remove (lambda (file)
                        (string-match-p "\\`diff_lsp_"
                                        (file-name-nondirectory (or file ""))))
                      recentf-list))))

(defun diff-lsp--text-document-did-close (orig-fn &rest args)
  "Close the diff buffer's document, stopping its server if it was the last.
The first of ARGS non-nil keeps the server, as for ORIG-FN."
  (if (diff-lsp--valid-buffer)
      (progn
        (diff-lsp--clean-recentf-list)
        (with-demoted-errors "Error sending didClose for diff-lsp: %S"
          (lsp-notify "textDocument/didClose"
                      `(:textDocument ,(lsp--text-document-identifier))))
        (mapc #'diff-lsp--forget-buffer (diff-lsp--workspaces))
        (unless (car args)
          (diff-lsp--shutdown-unused-workspaces)))
    (apply orig-fn args)))


(defun diff-lsp--disconnect (orig-fn &rest args)
  (if (diff-lsp--valid-buffer)
      (message "Skipping lsp-disconnect for diff-lsp tempfile.")
    (apply orig-fn args)))


;; I DON't think i actually need this one
(defun diff-lsp--after-set-visited-file-name (orig-fn &rest args)
  (if (diff-lsp--valid-buffer)
      (message "Skipping lsp--after-set-visited-file-name for diff-lsp tempfile.")
    (apply orig-fn args)))

;; Headerline / breadcrumb handling
(defun diff-lsp--build-file-string (orig-fn &rest args)
  "wrapper function"
  (if (diff-lsp--valid-buffer)
      (diff-lsp--file-string)
    (apply orig-fn args)))

(defun diff-lsp--file-string()
  "returns name of the file that the cursor section is in, falls back to PR
Author if not in a file.  Uses Author since Code-Review mode already puts the title."
  (save-excursion
    (while (and (not (bobp))
                (not (looking-at "modified\\|new file\\|deleted\\|Author")))
      (forward-line -1))
    (if (looking-at "modified\\|new file\\|deleted")
        (thing-at-point 'line)
      nil)))


(defun my/clean-lsp-diffs-from-recentf ()
  "Remove all files matching /tmp/diff_lsp* from the recentf list."
  (interactive)
  (when (boundp 'recentf-list)
    (let ((orig-length (length recentf-list)))
      ;; Filter out any files that match the pattern
      (setq recentf-list
            (seq-remove (lambda (file)
                          (string-match-p "^/tmp/diff_lsp" file))
                        recentf-list))
      ;; If items were actually removed, save the updated list to disk
      (when (and (/= orig-length (length recentf-list))
                 (fboundp 'recentf-save-list))
        (recentf-save-list)))))


;; Run the cleanup function every 10 seconds, starting immediately

;;;###autoload
(defun diff-lsp-setup-advice()
  "Call this function or add a call to it in your init to "
  (interactive)

  (advice-add 'lsp :around #'diff-lsp--entrypoint)
  (advice-add 'lsp-f-same? :around #'diff-lsp--lsp-f-same?)
  (advice-add 'lsp--calculate-root :around #'diff-lsp--calculate-root)
  (advice-add 'lsp--client-priority :around #'diff-lsp--client-priority)
  (advice-add 'buffer-file-name :around #'diff-lsp--buffer-file-name)
  (advice-add 'dap--after-open :around #'diff-lsp--dap--after-open)
  (advice-add 'lsp--cur-line :around #'diff-lsp--cur-line)
  (advice-add 'lsp--text-document-did-close :around #'diff-lsp--text-document-did-close)
  (advice-add 'lsp-disconnect :around #'diff-lsp--disconnect)
  (advice-add 'lsp--after-set-visited-file-name :around #'diff-lsp--after-set-visited-file-name)
  (advice-add 'lsp-headerline--build-file-string :around #'diff-lsp--build-file-string)
  ;; And finally:
  ;; This is needed for both on startup and when we re-draw the buffer after each comment is added/removed
  ;; however, since the diff-lsp process wasn't stopped, we just reconnect to it via the built in
  ;; lsp-mode workspaces.
  (add-hook 'code-review-mode-hook #'lsp)
  (add-hook 'my-code-review-mode-hook #'lsp)

  (run-at-time 0 10 #'my/clean-lsp-diffs-from-recentf)
  )

;;;###autoload
(defun diff-lsp-remove-advice ()
  "Remove all diff-lsp advice added by `diff-lsp-setup-advice`."
  (interactive)
  (advice-remove 'lsp #'diff-lsp--entrypoint)
  (advice-remove 'lsp-f-same? #'diff-lsp--lsp-f-same?)
  (advice-remove 'lsp--calculate-root #'diff-lsp--calculate-root)
  (advice-remove 'lsp--client-priority #'diff-lsp--client-priority)
  (advice-remove 'buffer-file-name #'diff-lsp--buffer-file-name)
  (advice-remove 'dap--after-open #'diff-lsp--dap--after-open)
  (advice-remove 'lsp--cur-line #'diff-lsp--cur-line)
  (advice-remove 'lsp--text-document-did-close #'diff-lsp--text-document-did-close)
  (advice-remove 'lsp-disconnect #'diff-lsp--disconnect)
  (advice-remove 'lsp--after-set-visited-file-name #'diff-lsp--after-set-visited-file-name)
  (advice-remove 'lsp-headerline--build-file-string #'diff-lsp--build-file-string)
  ;; Added by versions that shifted the column; gone from the setup above.
  (advice-remove 'lsp--text-document-position-params 'diff-lsp--text-document-position-params)
  (remove-hook 'code-review-mode-hook #'lsp)
  (remove-hook 'my-code-review-mode-hook #'lsp)
  )

(provide 'diff-lsp)
;;; diff-lsp.el ends here
