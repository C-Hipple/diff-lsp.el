# diff-lsp.el
Emacs package for using with diff-lsp with magit &amp; code-review or code-review-server


## Functionality

`diff-lsp.el` is for configuring [diff-lsp](https://www.github.com/C-Hipple/diff-lsp) to run in various diff modes, allowing your lsp servers to parse diffs (using the full source code, not just the contents of the diff)

The end vision is to have it active on magit-status and [code-review](https://www.github.com/C-Hipple/code-review) buffers to make our lives easier as developers.

## Usage

Add a call to the setup function to your init or call it manually when you want to use diff-lsp automatically.

```elisp
(diff-lsp-setup-advice)
```

To remove it, run
```elisp
(diff-lsp-remove-advice)
```


## Configuration

You can tweak your tempfile location if you so desire via adjusting.  The default value is `/tmp/`

Note that diff-lsp will also need to know where you're writing this tmp file, and this is where it checks by default.

```elisp
(setq diff-lsp-tempfile-dir "/tmp/")
```

You can also adjust which major modes are active using.  Default value is code-review-mode only and my-code-review-mode.

```elisp
(setq diff-lsp-major-modes '(code-review-mode magit-status-mode))
```

A review whose buffer has a `Worktree:` header gets a diff-lsp server of its own, rooted at that worktree, so each PR is answered from its own checkout; reviews without one share a server at the project's root. A server stops when its last review buffer is killed. To keep them running:

```elisp
(setq diff-lsp-keep-workspace-alive t)
```

Definitions and references jump to the source files (in the PR's worktree when the review has one). diff-lsp can also return locations inside the diff itself (its `diffLocations` option), but it names them by the tempfile and its 1-based line, so Emacs would open the raw tempfile rather than move within the review. That is why the default here is `"off"`; set it before diff-lsp starts to change it.

```elisp
(setq diff-lsp-diff-locations "off") ; or "both" / "prefer"
```




## Installation

Not currently available on MELPA or other repositories.  You can use your favorite package manager to install directly from github.

### Spacemacs Installation

Simply add this to your `dotspacemacs-additional-packages` list

```elisp
  (diff-lsp :location (recipe
                     :fetcher github
                     :repo "C-Hipple/diff-lsp.el"
                     :files ("*.el")
                     )
          )
```

## Tests

They need `lsp-mode` and its dependencies on the load path, and no `diff-lsp` binary:

```sh
emacs -Q --batch --eval '(let ((default-directory "~/.emacs.d/elpa/")) (normal-top-level-add-subdirs-to-load-path))' \
  -l test/diff-lsp-tests.el -f ert-run-tests-batch-and-exit
```
