;;; fugitive.el --- Clone of vim fugitive -*- lexical-binding: t -*-

;;; License: GPL version 3
;;; Package-Requires: ((emacs "24.4") (xterm-color "2.0"))
;;; Version: 0.0.0
;;; URL: todo

;;; Commentary:

;;; Installation:


;;; TODO:
;;; -- log performance seems worse since moving to async style code. look into
;;; it.

;;; Code:
(require 'cl-lib)
(require 'xterm-color) ; external dependency
(require 'thingatpt)
(require 'xref) ; for `xref-pulse-momentarily'
(require 'project)

(defcustom fugitive-turn-on-diff-mode-p nil
  "When t, turn on `diff-mode' for git diff/show commands.
You may want to configure this to nil if you already have diff coloring from
git-delta or other git output modifiers.
Also `diff-mode' has performance issues on MS windows, scrolling is slow too.
You can always manually invoke M-x diff-mode.")

(defcustom fugitive-auto-inject-color-flag t
  "If t, inject --color flag to some git commands.
git log, git diff.
Inject '-c color.ui=always' for git status.
   (git is inconsistent with how to force colors)")

(defcustom fugitive-colorize-buffer-p t
  "If t, colorize the buffer via `xterm-color-colorize-buffer'.")


(defcustom fugitive-auto-inject-n-log-limit-p t
  "When t, auto inect -n NUM to git log commands with `fugitive-default-n-log-limit'.
Needed because paging is not used with `shell-commmand'.
Large --graph logs can crash Emacs.
Or large logs can just be slow and you typically only need recent logs.")

(defcustom fugitive-default-n-log-limit "256"
  "Integer (in string form) for inection of -n NUM to git log commands.")

(defcustom fugitvie-limit-file-log-show-to-file t
  "when t and in a log buffer filtered to 1 file, also limit the show command to the current file.")


(defcustom fugitive-auto-jump-to-first-parent t
  "When t auto jump the the first parent.
When nil allow the user to select a parent via `completing-read'.")

(defcustom fugitive-warn-quick-commit-p t
  "When t warn about the dangers of `fugitive-quick-commit'.
Prompt user before proceeding.")



(defcustom fugitive-juggle-home-env-var-p (eq system-type 'windows-nt)
  "When t set the environment var HOME to `fugitive-home-env-var' for the duration of a call to `fugitive-shell-command'.
Useful on Windows where you want HOME to be C:/Users/Username/ rather than C:/Users/Username/AppData/Roaming/ so permissions work right.")

;; (defvar fugitive-home-bak nil
;;   "Backup of the current value of environment variable HOME.
;; Used in conjection with `fugitive-juggle-home-env-var-p'.")

;; (defvar fugitive-home nil
;;   "Value to use for environment variable HOME that allows git settings to be found.
;; Used in conjection with `fugitive-juggle-home-env-var-p'.")

(defvar fugitive-home-env-var (if (eq system-type 'windows-nt)
                                  (concat "HOME=C:/Users/" (user-login-name) "/")
                                nil)
  "Environment variable HOME string that allows git settings to be found.
On Windows you may want HOME=C:/Users/Username/")





(defun fugitive-str-starts-with-p (string prefix)
  "Return t if STRING begins with PREFIX."
  (and (string-match (rx-to-string `(: bos ,prefix) t)
                     string)
       t))


(let ((seq 0)) ; private var. requires lexical binding
  (defun fugitive-new-output-buffer ()
    "Create a new output buffer with a unique name."
    (setq seq (+ 1 seq))
    (get-buffer-create (concat "*fugitive-"
                               (int-to-string seq)
                               "*"))))

(defun fugitive-pinned-buffer ()
  "Return the same buffer each time.
Useful to create a more REPL/terminal like experience."
  (get-buffer-create "*fugitive-pinned*"))

(defcustom fugitive-use-pinned-buffer nil
  "When t use the same buffer for fugitive output.
This creates a more terminal-like experience.

WARNING: Expirimental. Destroys colors from previous commands. Destroys
keybinds from previous log commands. If you switch git repos the `default-directory'
of the pinned buffer does not change, making things like git show HASH fail due to
acting against the wrong folder/repo!")

(defun fugitive-delete-buffers ()
  "Delete fugitive related buffers."
  (interactive)
  (let ((del-cnt 0))
    (cl-loop for b in (buffer-list)
             do
             (when (fugitive-str-starts-with-p (buffer-name b) "*fugitive-")
               (let ((win-to-close (get-buffer-window-list b))) ; cdr to skip current window
                 (cl-loop for w in win-to-close
                          do
                          (quit-window nil w)))
               (kill-buffer b)
               (cl-incf del-cnt))
             finally
             (message "%d fugitive buffer%s deleted."
                      del-cnt
                      (if (or (>= del-cnt 2)
                              (= del-cnt 0))
                          "s" "")))))

(defun fugitive-delete-buffers-except-current ()
  "Like `fugitive-delete-buffers' but skip active visited fugitive buffer."
  (interactive)
  (let ((del-cnt 0)
        (curr-buff (current-buffer)))
    (cl-loop for b in (buffer-list)
             do
             (when (and (not (eq curr-buff b))
                        (fugitive-str-starts-with-p (buffer-name b) "*fugitive-"))
               (let ((win-to-close (get-buffer-window-list b))) ; cdr to skip current window
                 (cl-loop for w in win-to-close
                          do
                          ;; (delete-window w)
                          ;; quit-window is nice becuase it closes window only if it was newly created, not if the split was there beforehand.
                          ;; FYI: (quit-window t w) would not kill the buffer if win was not visible
                          (quit-window nil w)))
               (kill-buffer b)
               (cl-incf del-cnt))
             finally
             (message "%d fugitive buffer%s deleted."
                      del-cnt
                      (if (or (>= del-cnt 2)
                              (= del-cnt 0))
                          "s" "")))))


;; only used when `fugitive-use-pinned-buffer' is t.
(defvar fugitive--pos-before-insert 0)

;;;###autoload
(defun fugitive-shell-command (&optional cmd buff force-read-p hide-output-p filename stop-echo)
  "Run a git command.
Display output in an Emacs buffer.
Attempt to detect output type: log, diff, etc.
Possibly turn on a mode or colorize buffer depending on output type.

CMD is the command. Intended to be a git command but it doesn't have to be.
If nil, the user will be prompted for a command.

BUFF is the buffer to display output in. A new buffer is automatcially created
if nil.

FORCE-READ-P will delay execution of the git command and allow the user to
edit/supply it, even if cmd has a value.

HIDE-OUTPUT-P will avoid popping up the output buffer BUFF. Useful for quick
rapid fire commands like `fugitive-quick-commit'.

FILENAME will become a buffer local var in the log output buffer. Used to limit the
show command to the file.

STOP-ECHO will prevent echoing cmd in the minibuffer when t."
  (interactive)

  (let ((process-environment (if fugitive-juggle-home-env-var-p
                                 (cons fugitive-home-env-var process-environment)
                               ;; else just use process-environment as-is
                               process-environment)))

    ;; (when fugitive-juggle-home-env-var-p
    ;;   (setenv "HOME" fugitive-home))

    (when (or (null cmd) force-read-p)
      ;; read-shell-command supports command line completion
      (setq cmd (read-shell-command "cmd: " (or cmd "git ")))
      ;; (setq cmd (read-string "cmd: " "git "))
      )

    (let* ((buff (or buff ; buff passed in
                     (if fugitive-use-pinned-buffer
                         (fugitive-pinned-buffer)
                       (fugitive-new-output-buffer))))
           ;; shadow var to prevent mini buffer display
           (max-mini-window-height 0)
           (log-p (fugitive-str-starts-with-p cmd "git log"))
           (branch-p (fugitive-str-starts-with-p cmd "git branch"))
           (diff-p (and (not log-p)
                        (or (fugitive-str-starts-with-p cmd "git diff")
                            ;; (fugitive-str-starts-with-p cmd "git show")
                            )))
           (status-p (and (not diff-p)
                          (fugitive-str-starts-with-p cmd "git status")))
           (show-p (and (not status-p)
                        (fugitive-str-starts-with-p cmd "git show")
                        ;; exclude other command starting with "show"
                        (not (fugitive-str-starts-with-p cmd "git show-ref"))
                        (not (fugitive-str-starts-with-p cmd "git show-index"))
                        (not (fugitive-str-starts-with-p cmd "git show-branch"))))
           (blame-p (and (not show-p)
                         (fugitive-str-starts-with-p cmd "git blame")))
           (grep-p (fugitive-str-starts-with-p cmd "git grep")))
      ;; inject --color flag for logs. For diffs, diff-mode does a good job with colors
      (when (and fugitive-auto-inject-color-flag
                 log-p)
        ;; inject --color immediately after "git log"
        (let* ((i (length "git log")))
          (setq str (concat (substring-no-properties cmd 0 i)
                            " --color "
                            (substring-no-properties cmd i nil)))
          (setq cmd str)))

      (when (and fugitive-auto-inject-color-flag
                 branch-p)
        ;; inject --color immediately after "git branch"
        (let* ((i (length "git branch")))
          (setq str (concat (substring-no-properties cmd 0 i)
                            " --color "
                            (substring-no-properties cmd i nil)))
          (setq cmd str)))

      (when (and fugitive-auto-inject-color-flag
                 grep-p)
        ;; inject --color immediately after "git grep"
        (let* ((i (length "git grep")))
          (setq str (concat (substring-no-properties cmd 0 i)
                            " --color "
                            (substring-no-properties cmd i nil)))
          (setq cmd str)))

      (when (and fugitive-auto-inject-color-flag
                 diff-p)
        ;; inject --color immediately after "git diff"
        (let* ((i (length "git diff")))
          (setq str (concat (substring-no-properties cmd 0 i)
                            " --color "
                            (substring-no-properties cmd i nil)))
          (setq cmd str)))

      (when (and fugitive-auto-inject-color-flag
                 show-p)
        ;; inject --color immediately after "git show"
        (let* ((i (length "git show")))
          (setq str (concat (substring-no-properties cmd 0 i)
                            " --color "
                            (substring-no-properties cmd i nil)))
          (setq cmd str)))

      ;; inject limit to # of logs returned. Emacs chokes on massive graph logs.
      (when (and log-p
                 fugitive-auto-inject-n-log-limit-p
                 ;; only inject if -n filter was not already supplied
                 (null (string-search "-n" cmd)))
        ;; inject -n 4000 immediately after "git log"
        (let* ((i (length "git log")))
          (setq str (concat (substring-no-properties cmd 0 i)
                            " -n "
                            fugitive-default-n-log-limit ; (int-to-string fugitive-default-n-log-limit)
                            " "
                            (substring-no-properties cmd i nil)))
          (setq cmd str)))

      (when (and fugitive-auto-inject-color-flag
                 status-p)
        ;; inject Inject "-c color.ui=always" immediately after "git "
        (let* ((i (length "git ")))
          (setq str (concat (substring-no-properties cmd 0 i)
                            "-c color.ui=always "
                            (substring-no-properties cmd i nil)))
          (setq cmd str)))



      ;; ;; run command
      ;; (shell-command cmd buff)

      ;; run cmd. use process to avoid freezing emacs.
      ;; make cmd-complete-fn a closure to capture variables: log-p, diff-p, blame-p
      (let (;; setting process-connection-type to nil avoids a "hang" on macOS
            ;; see https://www.reddit.com/r/emacs/comments/17wklf7/how_do_i_speed_up_output_from_an/?rdt=58905
            (process-connection-type nil)
            ;; TODO: look into the below 2 settings for possible improved performance
            (read-process-output-max 4194304) ;(* 4 1024 1024)
            (process-adaptive-read-buffering nil)
            (cmd-complete-fn (lambda (p msg)
                               ;; GUARD
                               (when (memq (process-status p) '(exit signal))
                                 ;;(message (concat (process-name p) " - " msg))
                                 (let ((buff (process-buffer p)))
                                   (with-current-buffer buff
                                     ;; (print `(:log-p ,log-p :diff-p ,diff-p :blame-p ,blame-p :buffer-name ,(buffer-name buff)))

                                     ;; alwyas call (xterm-color-colorize-buffer) now that i'm using the process sentinel more commands
                                     ;; seem to have speical colors, and diff is using git-delta colors!
                                     ;; (xterm-color-colorize-buffer)
                                     ;; TURN on a specialized mode for specific output types
                                     (cond (log-p
                                            ;; turn on this first before buffer becomes read-only via fugitive-log-mode
                                            (when fugitive-colorize-buffer-p
                                              (xterm-color-colorize-buffer))
                                            (fugitive-log-mode) ; mode tailored for logs
                                            ;; log outputtype is useful so `fugitive-hash' can correctly search for the commit hash on current line.
                                            (setq-local fugitive-log-type (fugitive-guess-log-output-type cmd))
                                            (setq-local bl-filename filename)
                                            (setq-local fugitive-jump-stack '())
                                            ;; (log-view-mode) ; TODO: fix. doesn't work right.
                                            ;; (vc-git-log-view-mode)

                                            ;; turn off word wrap
                                            (unless truncate-lines
                                              (toggle-truncate-lines)))

                                           (branch-p (when fugitive-colorize-buffer-p
                                                       (xterm-color-colorize-buffer))
                                                     ;; turn off word wrap
                                                     (unless truncate-lines
                                                       (toggle-truncate-lines)))

                                           (diff-p (when fugitive-turn-on-diff-mode-p
                                                     (diff-mode))
                                                   ;; turn on colors *after* diff mode or it doesnt' work right with git-delta colors
                                                   (when fugitive-colorize-buffer-p
                                                     (xterm-color-colorize-buffer)))
                                           (status-p (when fugitive-colorize-buffer-p
                                                       (xterm-color-colorize-buffer)))
                                           (show-p (when fugitive-turn-on-diff-mode-p
                                                     (diff-mode))
                                                   (when fugitive-colorize-buffer-p
                                                     (xterm-color-colorize-buffer)))
                                           (blame-p (when fugitive-colorize-buffer-p
                                                      (xterm-color-colorize-buffer))
                                                    ;; turn off word wrap
                                                    (unless truncate-lines
                                                      (toggle-truncate-lines)))
                                           ;; TODO: verify colorization as a fallback doesn't mess anything up.
                                           (t (when fugitive-colorize-buffer-p
                                                (xterm-color-colorize-buffer))))

                                     (when fugitive-use-pinned-buffer
                                       ;; pinned buffers are more like a REPL.
                                       ;; take user to the end of the buffer and add newline for visual separation.
                                       (goto-char (point-max))
                                       (insert "\n\n"))

                                     ;; disable native line numbers.
                                     ;; NOTE: must set this AFTER any major modes like `fugitive-log-mode' are turned on as
                                     ;; major modes wipe out buffer local vars.
                                     (setq display-line-numbers nil))

                                   ;; show output
                                   (unless hide-output-p
                                     (display-buffer buff)
                                     (when fugitive-use-pinned-buffer
                                       ;; more repl-like experience.
                                       (select-window (get-buffer-window buff))
                                       ;; goto top of the newly inserted text, not the literal end of the buffer. more useful for logs.
                                       (goto-char fugitive--pos-before-insert)
                                       ;; remember current end of buffer as it will be the "top" after the next commmand
                                       (setq fugitive--pos-before-insert (point-max))
                                       (recenter-top-bottom)))

                                   (when (and (boundp 'evil-mode) evil-mode)
                                     ;; When using evil-mode and emacs 30+ the cursor becomes a bar | even when the buffer is in normal mode.
                                     ;; Switching to the buffer and calling (redisplay t) fixes it but is slow. evil-refresh-cursor is faster.
                                     (with-current-buffer buff
                                       (evil-refresh-cursor)))

                                   ;; (goto-char (point-max)) ;; end of buffer
                                   ;; (insert output-str) ;; this is done already by `start-process-shell-command'.
                                   ;; don't message complete for now. it wipes out command output
                                   ;; (message "cmd complete")

                                   ;; (when fugitive-juggle-home-env-var-p
                                   ;;   ;; TODO: handle case where git command hangs and never completes, thus never rolling back the HOME env var.
                                   ;;   ;;       for example git commit currenlty doesn't work as the editor is never accessed and forever hangs.
                                   ;;   (setenv "HOME" fugitive-home-bak))

                                   ;; return otuput buffer
                                   buff)))))
        (set-process-sentinel (start-process-shell-command "fugitive-proc" buff cmd)
                              cmd-complete-fn))

      ;; escape % characters as `message' thinks they are message params!!!
      (unless stop-echo
        (message (string-replace "%" "%%" cmd))) ; echo final cmd actually run. may have --color injected.
      ;; show output
      ;; (display-buffer buff)
      ;; (switch-to-buffer-other-window buff)

      ;; (with-current-buffer buff
      ;;   ;; TURN on a specialized mode for specific output types
      ;;   (cond (log-p
      ;;          ;; turn on this first before buffer becomes read-only via fugitive-log-mode
      ;;          (xterm-color-colorize-buffer)
      ;;          (fugitive-log-mode) ; mode tailored for logs
      ;;          ;; (log-view-mode) ; TODO: fix. doesn't work right.
      ;;          ;; (vc-git-log-view-mode)
      ;;          )
      ;;         (diff-p (diff-mode))
      ;;         (blame-p (xterm-color-colorize-buffer))))

      ;; return output buffer. Likely nil due to the new async stuff. Must sleep if you
      ;; want to capture this. TODO: look into hwo to wait (ie WaitGroups) in the calling
      ;; code in elisp.
      buff)))

;;;###autoload
(defun fugitive-find-local-only-branches-ediff ()
  "Use an ediff session to help find branches without a remote tracking branch."
  (interactive)
  (let ((buff-local (fugitive-new-output-buffer))
        (buff-remote (fugitive-new-output-buffer)))
    ;; use synchronous shell-command to simplify things. just wait for everything to complete before ocmparing.
    ;; TODO: go back to async again. But use a waitGroup technique instead of sleep
    ;; NOTE: windows literally displays the quote '. but the quote is needed on mac!
    (let ((quote (if (eq system-type 'windows-nt) "" "'")))
      (shell-command (format "git for-each-ref --format=%s%%(refname:short)%s refs/heads/" quote quote) buff-local)
      (shell-command (format "git for-each-ref --format=%s%%(refname:short)%s refs/remotes/" quote quote) buff-remote))
    ;; (shell-command "git branch" buff-local)
    ;; (shell-command "git branch -r" buff-remote)
    (ediff-buffers buff-local buff-remote))

  ;; (let ((buff-local (fugitive-shell-command "git branch"))
  ;;       (buff-remote (fugitive-shell-command "git branch -r")))
  ;;   ;; now that fugitive-shell-command works in an aync way it's returning buff
  ;;   ;; before the cmd is complete! For now just sleep as a ham-fisted way to make
  ;;   ;; it work. Branch commands should complete within a fraction of a second for sure.
  ;;   (let ((duration (if (eq system-type 'windows-nt)
  ;;                       0.2;1.0 ; TODO: test to find out how much time windows needs.
  ;;                     0.2)))
  ;;     (sleep-for duration))
  ;;   (ediff-buffers buff-local buff-remote))
  )

;;;###autoload
(defun fugitive-find-local-only-branches-direct ()
  "Find branches without a remote tracking branch by grepping remote data.
Flawed implementation:
   Doesn't handle multiple remotes.
   Assumes alias name origin.
   Depends on grep. It may not be available on windows."
  (interactive)
  ;; this command works on mac. maybe not windows
  ;; { git branch -vv | grep -v origin & git branch -vv | grep ": gone]"; }
  (fugitive-shell-command "{ git branch -vv | grep -v origin & git branch -vv | grep \": gone]\"; }"
                          (get-buffer-create (fugitive-new-output-buffer))))

(defun fugitive-curr-filename ()
  "Get file name of current buffer.
Empty string if buffer does not visit a file."
  (let ((filename (buffer-file-name)))
    (if (null filename)
        ""
      ;; else
      (file-name-nondirectory filename))))

;; Overall i prefer `vc-next-action' over `fugitive-quick-commit'. Becuase vc is fast
;; enough and gives more time to review the diff, write a commit message, abort, etc.
;; But this quick fn is good as an expiriment for truly rapid fire commits.
;;;###autoload
(cl-defun fugitive-quick-commit ()
  "Save, stage, and commit the current buffer/file.

This is similar in spirit to `vc-next-action' in that it is focused on the current file.
But this fn does not assume the goal, it has 1 goal: make a save point commit for
the current file.

The commit message defaults to WIP (work in progress) to emphasize the quick save.

WARNING: If the staging area has changes those will be commited too!

It is reccomended to only call this fn while working in a feature branch where you
will squash away all the junk commits later. Or in your personal files where you
don't care about a narrative history and just want to make roll back points."
  (interactive)

  ;; GUARD: warn user of potential issues of rapid fire quick commits
  (when fugitive-warn-quick-commit-p
    (if (yes-or-no-p "WARNING: Ensure your staging area is empty as this command will commit
all staged changes.

It is reccomended to only run this command in feature branches where you plan to squash junk
commits later. Or in your personal files where you don't care about a narrative history and
just want to generate save points.

Proceed?")
        ;; avoid subsequent warning prompts after user confirms.
        (setq fugitive-warn-quick-commit-p nil)
      ;; else abort
      (cl-return-from fugitive-quick-commit)))

  ;; save the current buffer
  (basic-save-buffer)
  (let ((buff (fugitive-new-output-buffer))
        (filename (fugitive-curr-filename)))
    ;; stage. not async as we need this to complete before proceeding.
    (shell-command (concat "git add " filename)
                   buff)
    ;; commit
    (fugitive-shell-command (concat "git commit -m \"WIP: " filename "\"")
                            buff nil t)))

;;;###autoload
(cl-defun fugitive-fetch ()
  "Fetch from selected remote."
  (interactive)
  (let* ((remotes (fugitive-get-remote-aliases))
         (remote-fetch (completing-read "remote to fetch: " remotes nil t
                                        (if (= (length remotes) 1)
                                            (car remotes) ; 1 remote, pre-select it.
                                          nil))))
    (let ((process-environment (if fugitive-juggle-home-env-var-p
                                   (cons fugitive-home-env-var process-environment)
                                 ;; else just use process-environment as-is
                                 process-environment)))
     ;; fetch. async.
     (fugitive-shell-command (concat "git fetch " remote-fetch)))))


;;;###autoload
(cl-defun fugitive-fetch-sync ()
  "Fetch from selected remote synchronously.
Useful in a chain of commands where we must wait for the fetch to finish."
  (interactive)
  (let* ((buff (fugitive-new-output-buffer))
         (remotes (fugitive-get-remote-aliases))
         (remote-fetch (completing-read "remote to fetch: " remotes nil t
                                        (if (= (length remotes) 1)
                                            (car remotes) ; 1 remote, pre-select it.
                                          nil))))
    (let ((process-environment (if fugitive-juggle-home-env-var-p
                                   (cons fugitive-home-env-var process-environment)
                                 ;; else just use process-environment as-is
                                 process-environment)))
     ;; fetch. not async as we need this to complete before proceeding.
     (shell-command (concat "git fetch " remote-fetch) buff))))

;;;###autoload
(cl-defun fugitive-fetch-n-log ()
  "Fetch from selected remote.
Then show a delta log between selected branch..remote/branch. "
  (interactive)
  (let* ((buff (fugitive-new-output-buffer))
         (remotes (fugitive-get-remote-aliases))
         (remote-fetch (completing-read "remote to fetch: " remotes nil t
                                        (if (= (length remotes) 1)
                                            (car remotes) ; 1 remote, pre-select it.
                                          nil))))
    (let ((process-environment (if fugitive-juggle-home-env-var-p
                                   (cons fugitive-home-env-var process-environment)
                                 ;; else just use process-environment as-is
                                 process-environment)))
     ;; fetch. not async as we need this to complete before proceeding.
     (shell-command (concat "git fetch " remote-fetch) buff))
    ;; show delta log. branch..remote/branch
    (let* ((local-branches (fugitive-get-branches-local))
           (curr-branch (fugitive-get-curr-branch-str))
           (branch (completing-read "branch: " local-branches nil t
                                    (cond ((= (length local-branches) 1)
                                           (car local-branches)) ; 1 branch, pre-select it.
                                          ((and (not (null curr-branch))
                                                (not (string-equal "" curr-branch)))
                                           curr-branch)
                                          (t nil))))
           ;; git config branch.<name>.remote
           ;; (remote (fugitive-get-remote-for-branch branch))
           )

      ;; GUARD: can't delta curr branch if it's a local only branch (ie no remote)
      ;; (when (string-equal remote "")
      ;;   (message "No corresponding remote branch for %s. Abort delta log."
      ;;            branch)
      ;;   (cl-return-from fugitive-fetch-n-log))

      ;; delta log. branch..remote/branch
      (fugitive-log-between branch
                            (concat remote-fetch "/" branch)
                            buff))))

;;;###autoload
(defun fugitive-blame ()
  "Prepare the git command with common options for blame."
  (interactive)
  ;; git blame --color-lines --color-by-age -- init.el
  (let ((cmd (concat
              "git blame --color-lines --color-by-age -- "
              (fugitive-curr-filename))))
    (fugitive-shell-command cmd nil t)))


;;;###autoload
(defun fugitive-curr-branch ()
  "Get the current branch"
  (interactive)
  (fugitive-shell-command "git rev-parse --abbrev-ref HEAD"))

;;;###autoload
(defun fugitive-select-branch-or-tag ()
  "Select a branch or tag via completing read.
Use curr branch as the initial input."
  (interactive)
  (let ((curr-branch (fugitive-get-curr-branch-str))
        (all-revs (fugitive-get-branches-and-tags)))
    (completing-read "rev: " all-revs nil nil curr-branch)))


;;;###autoload
(defun fugitive-quick-status ()
  "Run git status -sb"
  (interactive)
  ;; shadow default-directory to see full file path, avoiding "../../.."
  (let ((default-directory (fugitive-proj-root-or-current-dir)))
    (fugitive-shell-command "git status -sb"))
  ;; (fugitive-shell-command "git status -sb")
  )


;;;###autoload
(defun fugitive-log ()
  "Typical one line log.
It should be relatively quick even for larger logs."
  (interactive)
  (let ((cmd (concat "git log --oneline --pretty=format:\"%C(auto)%h %ad [38;5;74m%an%C(auto)%d %s\" " fugitive-date-format
                     " -n "  fugitive-default-n-log-limit " ")))
    (fugitive-shell-command cmd nil t))
  ;; (fugitive-shell-command "git log --oneline --decorate=short -n 500 " nil t)
  )


;;;###autoload
(defun fugitive-log-no-color ()
  "Like `fugitive-log' but also disable colorization for even more speed."
  (interactive)
  (let ((fugitive-auto-inject-color-flag nil)
        (fugitive-colorize-buffer-p nil)
        (cmd (concat "git log --oneline --pretty=format:\"%h %ad %an%d %s\" " fugitive-date-format
                     " -n " fugitive-default-n-log-limit " " )))
    (fugitive-shell-command cmd nil t)
    ;; (fugitive-shell-command "git log --oneline --decorate=short -n 500 " nil t)
    ))

;;;###autoload
(defun fugitive-log-first-parent ()
  "Prepare the git command with common options for a first-parent log.
This might be a bit faster than --graph logs as it doesn't need to render branches
as they are collapsed under the parent merge commit.
Also seems faster than normal logs with no --graph or --first-parent."
  (interactive)
  (let ((cmd (concat "git log --oneline --pretty=format:\"%C(auto)%h %ad [38;5;74m%an%C(auto)%d %s\" " fugitive-date-format " --first-parent -n " fugitive-default-n-log-limit " ")))
    (fugitive-shell-command cmd nil t))
  ;; (fugitive-shell-command "git log --oneline --decorate=short --first-parent -n 500 " nil t)
  )

;;;###autoload
(defun fugitive-log-first-parent-no-color ()
  "Like `fugitive-log-first-parent' but also disable colorization for even more speed.
This is the fastest log."
  (interactive)
  (let ((fugitive-auto-inject-color-flag nil)
        (fugitive-colorize-buffer-p nil)
        (cmd (concat "git log --oneline --pretty=format:\"%h %ad %an%d %s\" " fugitive-date-format " --first-parent -n " fugitive-default-n-log-limit " ")))
    (fugitive-shell-command cmd nil t)
   ;; (fugitive-shell-command "git log --oneline --decorate=short --first-parent -n 500 " nil t)
   ))


;;;###autoload
(defun fugitive-log-file (&optional start end)
  "Prepare the git command with for a log of a single file.
Uses the file of the current buffer.
If a region is selected, filter log further down to that line number range."

  ;; NOTE: avoiding (interactive "r"). It breaks in the case where Emacs has
  ;; just started up with no mark set yet.
  (interactive (if (use-region-p)
                   ;; use selected region for `start' and `end'
                   (list (region-beginning) (region-end))
                 ;; else no start/end for region
                 (list nil nil)))

  (let* ((filename (fugitive-curr-filename))
         (region-p (and (not (null start)) (not (null end))))
         (line-start (if region-p (line-number-at-pos start) nil))
         (line-end (if region-p (line-number-at-pos end) nil)))

    (if region-p
        ;; git log -L 625,630:fugitive.el
        (fugitive-shell-command (concat "git log -L " (number-to-string line-start) "," (number-to-string line-end) ":" filename " -n " fugitive-default-n-log-limit)
                                nil t nil filename)
      ;; (fugitive-shell-command (concat "git log -L " (number-to-string line-start) "," (number-to-string line-end) ":" filename " --oneline --pretty=format:\"%C(auto)%h %ad [38;5;74m%an%C(auto)%d %s\" " fugitive-date-format " -n " fugitive-default-n-log-limit)
      ;;                           nil t nil filename)

      ;; else no region. normal file log
      (fugitive-shell-command (concat "git log --oneline --pretty=format:\"%C(auto)%h %ad [38;5;74m%an%C(auto)%d %s\" " fugitive-date-format " -n " fugitive-default-n-log-limit " -- " filename)
                              ;; (concat "git log --oneline --decorate=short -n 500 -- " (fugitive-curr-filename))
                              nil t nil filename))))

;;;###autoload
(defun fugitive-log-folder ()
  "Prepare the git command with for a log of a single folder."
  (interactive)
  (fugitive-shell-command (concat "git log --oneline --pretty=format:\"%C(auto)%h %ad [38;5;74m%an%C(auto)%d %s\" " fugitive-date-format " -n " fugitive-default-n-log-limit " -- " (read-directory-name "dir: " nil nil t))
                          nil t))

;;;###autoload
(defun fugitive-log-graph-compact ()
  "Prepare the git command with common options for graph view."
  (interactive)
  (fugitive-shell-command (concat "git log --oneline --decorate=short --graph -n "
                                  fugitive-default-n-log-limit " ")
                          nil t))


;; NOTE: medium and long graph logs don't colorize the hash until %C(auto) turns it back on

;;;###autoload
(defun fugitive-log-graph-medium ()
  "Prepare the git command with common options for graph view."
  (interactive)
  (fugitive-shell-command (concat "git log --graph --pretty=format:\"%C(auto)%h [38;5;74m%an%C(auto)%d %s\" -n "
                                  fugitive-default-n-log-limit " ")
                          nil t))

;; just documenting some possible date formats.
;; "--date=short"
;; "--date=format:\"%-Y-%-m-%d\""
;; "--date=format:\"%-m-%-d-%Y %I:%M%p\""
;; "--date=format:\"%-Y-%-m-%d %I:%M%p\""


;; formats used for the --date format in git log.
;; powered by strftime and OS specific which flags are supported.
;; TODO: verify darwin format works for all other emacs supported OS systems.
;; %y = 2 digit year. good for reducing width of the log output.
;; %_H = 24 hour clock, space padded single digit hour
;; %p = am/pm in the date-format
;; %z utc offset
;; format: = use commiters time zone. requires utc offset to properly interpret.
;; format-local: = translate dates to current user's timezone. can skip utc offset, saving space
;;                 Caveat: it still uses daylight savings hours which require an offset to interpret correctly.
;;                 But if you assume everything from the perspective of the local user that may be OK.
;; see ANSI escape codes for advaned coloring: https://gist.github.com/fnky/458719343aabd01cfb17a3a4f7296797#colors--graphics-mode
;; NOTE: the colors escape codes are not faces as they are for the terminal, not Emacs.
;; foreground escape: ESC[38;5;{ID}m  ;where {ID} is repalced iwth color number from 0-255
;; background escape: ESC[48;5;{ID}m
;; reset escape:      ESC[m           ;clear bg/fg colors going forward
(defvar fugitive-date-formats
  '((windows-nt dark  "--date=format-local:\"[48;5;0m[38;5;245m%y[m[38;5;255m%m[38;5;250m%d[38;5;120m%H[48;5;0m[38;5;34m%M[m\"")
    ;; (windows-nt light "--date=format-local:\"[38;5;0m%y[48;5;224m[38;5;0m%m[48;5;224m[38;5;0m%d[m[38;5;21m%H[48;5;255m[38;5;21m%M[m\"")
    (windows-nt light "--date=format-local:\"[48;5;255m[38;5;250m%y[m[38;5;0m%m[38;5;1m%d[38;5;0m%H[48;5;255m[38;5;21m%M[m\"")
    (darwin dark      "--date=format-local:\"[48;5;0m[38;5;245m%-y[m[38;5;255m%m[38;5;250m%d[38;5;120m%_H[48;5;0m[38;5;34m%M[m\"")
    (darwin light     "--date=format-local:\"[48;5;255m[38;5;250m%-y[m[38;5;0m%m[38;5;1m%d[38;5;0m%_H[48;5;255m[38;5;21m%M[m\"")))
;; (defvar fugitive-date-formats
;;   '((windows-nt . "--date=format-local:\"%y%m%d %H%M\"")
;;     (darwin .     "--date=format-local:\"%-y%m%d %_H%m\"")))

(defun fugitive-date-format-for-os-bg ()
  "Get the date format to use based on OS and light/dark background."
  (let* ((bg (frame-parameter nil 'background-mode))
         (format (caddar (cl-remove-if-not (lambda (s)
                                             (and (eq system-type (car s))
                                                  (eq bg (cl-second s))))
                                           fugitive-date-formats))))
    (when (null format) ; default to darwin format if not found.
      (let ((system-type 'darwin))
        (setq format (caddar (cl-remove-if-not (lambda (s)
                                                 (and (eq system-type (car s))
                                                      (eq bg (cl-second s))))
                                               fugitive-date-formats)))))
    format))

(defun fugitive-set-colors-for-os-bg ()
  "Re-calculate colors (based on current light or dark theme) and cache them again.

INFO: Colors are cached for performance. So when you switch from light->dark theme
or vice versa you are left with wrong colors."
  (interactive)
  (setq fugitive-date-format (fugitive-date-format-for-os-bg)))

;; the date format to use.
(defcustom fugitive-date-format (fugitive-date-format-for-os-bg)
  "Date format to use in git log.
Starting with --date=.")

;;;###autoload
(defun fugitive-log-graph-long ()
  "Prepare the git command with common options for graph view."
  (interactive)
  ;; (fugitive-shell-command "git log --oneline --graph -n 500 " nil t)

  ;; format output to include author, date/time.
  ;; git log --pretty=format:"%h%x09%an%x09%ad%x09%s" --graph --date=format:"%-m-%-d-%Y %-I:%M%p"
  ;; %C(auto) = turns color back on. can also do somehting like C(red) to flip color from that point onwards.
  ;; %h = abbreviated commit hash
  ;; %x09 = tab (character for code 9)
  ;; %an = author name
  ;; %ad = author date (format respects --date= option)
  ;; %d = tag name, branch name, HEAD, etc.
  ;; %s = subject
  ;; From kernel.org/pub/software/scm/git/docs/git-log.html (PRETTY FORMATS section)
  (let* ((cmd (concat "git log --graph --pretty=format:\"%C(auto)%h %ad [38;5;74m%an%C(auto)%d %s\" " fugitive-date-format " -n " fugitive-default-n-log-limit " ")))
                   ;; "git log --graph -n 500 --pretty=format:\"%C(auto)%h %ad %C(cyan)%an%C(#90ee90)%d%C(reset) %s\"
    (fugitive-shell-command cmd nil t)))

;;;###autoload
(defun fugitive-log-outgoing ()
  "Show outgoing commits that will be pushed to the remote."
  (interactive)
  ;; @{u} is the configured remote branch
  (let* ((cmd (concat "git log @{u}..HEAD --graph --pretty=format:\"%C(auto)%h %ad [38;5;74m%an%C(auto)%d %s\" " fugitive-date-format " -n " fugitive-default-n-log-limit " ")))
                   ;; "git log --graph -n 500 --pretty=format:\"%C(auto)%h %ad %C(cyan)%an%C(#90ee90)%d%C(reset) %s\"
    (fugitive-shell-command cmd nil t)))

;;;###autoload
(defun fugitive-log-graph-long-all ()
  "Same as `fugitive-log-graph-long', but with all branches."
  (interactive)
  (let* ((cmd (concat "git log --all --graph --pretty=format:\"%C(auto)%h %ad [38;5;74m%an%C(auto)%d %s\" " fugitive-date-format " -n " fugitive-default-n-log-limit " ")))
    (fugitive-shell-command cmd nil t)))



(defvar-local fugitive-log-type nil
  "Buffer local in git log output buffers.
Calculated by `fugitive-guess-log-output-type'.
Used by `fugitive-hash' to assist in finding the commit hash on curr line.

The log output types are:

`normal' via: git log.
Commit hashes are prefixed by \"^commit \".

`normal-one-line' via: git log --oneline
Commit hashes are are the first item on each line, no prefix.

`graph' via: git log --graph
Commit hashes are prefixed by \"*.+commit \".

`graph-one-line' via: git log --graph --oneline
Commit hashes are prefixed by a star, wild card range, then the hash (no commit text).
  \"*.+ \
")

(defvar-local bl-filename nil)

(defvar-local fugitive-jump-stack '()
  "List of jump points in a log buffer.
Pushed and popped via funcs `fugitive-parent-commits-jump-to', `fugitive-jump-back'.")

(defvar fugitive-log-graph-fn #'fugitive-log-graph-long
  "Default fn to use for graph in my hydra.")

;;;###autoload
(defun fugitive-log-graph ()
  "Prepare the git command with common options for graph view.
Use the default fn configured in `fugitive-log-graph-fn'."
  (interactive)
  (funcall fugitive-log-graph-fn))



;;;###autoload
(cl-defun fugitive-log-between (&optional rev1 rev2 buff)
  (interactive)
  ;; get rev1, rev2 from user if needed
  (when (or (null rev1) (null rev2))
    (let ((revs (fugitive-get-branches-and-tags)))
      (push "HEAD" revs) ;; TODO: look into this
      (when (null rev1)
        (setq rev1 (completing-read "rev1: " revs nil nil)))
      (when (null rev2)
        (setq rev2 (completing-read "rev2: " revs nil nil)))))
  ;; GUARD: return early if user failed to supply rev1 or rev2
  (when (or (null rev1) (null rev2)
            (string-equal rev1 "")
            (string-equal rev2 ""))
    (message "rev1 and rev2 are required.")
    (cl-return-from fugitive-log-between))
  ;; run command
  (let ((cmd (concat "git log " rev1 ".." rev2 " --graph --pretty=format:\"%C(auto)%h %ad [38;5;74m%an%C(auto)%d %s\" " fugitive-date-format " -n 2000 ")))
    (fugitive-shell-command cmd buff t)))

;;;###autoload
(cl-defun fugitive-diff-between (&optional rev1 rev2)
  (interactive)
  ;; get rev1, rev2 from user if needed
  (when (or (null rev1) (null rev2))
    (let ((revs (fugitive-get-branches-and-tags)))
      (push "HEAD" revs) ;; TODO: look into this
      (when (null rev1)
        (setq rev1 (completing-read "rev1: " revs nil nil)))
      (when (null rev2)
        (setq rev2 (completing-read "rev2: " revs nil nil)))))
  ;; GUARD: return early if user failed to supply rev1 or rev2
  (when (or (null rev1) (null rev2)
            (string-equal rev1 "")
            (string-equal rev2 ""))
    (message "rev1 and rev2 are required.")
    (cl-return-from fugitive-diff-between))
  ;; run command
  (fugitive-shell-command (format "git diff %s %s" rev1 rev2) nil t))

;;;###autoload
(cl-defun fugitive-list-files-between (&optional rev1 rev2)
  "Show files modified in a commit range."
  (interactive)
  ;; get rev1, rev2 from user if needed
  (when (or (null rev1) (null rev2))
    (let ((revs (fugitive-get-branches-and-tags)))
      (push "HEAD" revs) ;; TODO: look into this
      (when (null rev1)
        (setq rev1 (completing-read "rev1: " revs nil nil)))
      (when (null rev2)
        (setq rev2 (completing-read "rev2: " revs nil nil)))))
  ;; GUARD: return early if user failed to supply rev1 or rev2
  (when (or (null rev1) (null rev2)
            (string-equal rev1 "")
            (string-equal rev2 ""))
    (message "rev1 and rev2 are required.")
    (cl-return-from fugitive-list-files-between))
  ;; run command
  (fugitive-shell-command (format "git diff --name-only %s %s" rev1 rev2) nil t))


(defun fugitive-diff-file-unstaged ()
  "Diff an ustaged file.
Use completing read to select the file."
  (interactive)
  (let* ((files (fugitive-get-files-unstaged))
         ;; if only 1 file, pre select it
         (initial-input (if (= 1 (length files))
                            (car files)
                          nil))
         (file (completing-read "file: " files nil nil initial-input))
         ;; shadow default-directory to root so filenames work without ../../
         (default-directory (fugitive-proj-root-or-current-dir)))
    (fugitive-shell-command (concat "git diff -- " file))))

(defun fugitive-diff-file-staged ()
  "Diff a staged file.
Use completing read to select the file."
  (interactive)
  (let* ((files (fugitive-get-files-staged))
         ;; if only 1 file, pre select it
         (initial-input (if (= 1 (length files))
                            (car files)
                          nil))
         (file (completing-read "file: " files nil nil initial-input))
         ;; shadow default-directory to root so filenames work without ../../
         (default-directory (fugitive-proj-root-or-current-dir)))
    (fugitive-shell-command (concat "git diff --cached -- " file))))

(defun fugitive-file-stage ()
  "Stage an ustaged file.
Use completing read to select the file."
  (interactive)
  (let* ((files (append (fugitive-get-files-unstaged)
                        (fugitive-get-files-untracked)))
         ;; if only 1 file, pre select it
         (initial-input (if (= 1 (length files))
                            (car files)
                          nil))
         (file (completing-read "file: " files nil nil initial-input))
         ;; shadow default-directory to root so filenames work without ../../
         (default-directory (fugitive-proj-root-or-current-dir)))
    ;; use synchronous shell-command so it finishes before we update status UI
    (shell-command (concat "git add " file)))
  ;; refresh hydra status UI
  (fugitive-quick-status))

(defun fugitive-file-restore ()
  "Restore an ustaged file.
Use completing read to select the file."
  (interactive)
  (let* ((files (fugitive-get-files-unstaged))
         ;; if only 1 file, pre select it
         (initial-input (if (= 1 (length files))
                            (car files)
                          nil))
         (file (completing-read "file: " files nil nil initial-input))
         ;; shadow default-directory to root so filenames work without ../../
         (default-directory (fugitive-proj-root-or-current-dir)))
    ;; use synchronous shell-command so it finishes before we update status UI
    (shell-command (concat "git restore " file)))
  ;; refresh hydra status UI
  (fugitive-quick-status))

(defun fugitive-file-unstage ()
  "Unstage a staged file.
Use completing read to select the file."
  (interactive)
  (let* ((files (fugitive-get-files-staged))
         ;; if only 1 file, pre select it
         (initial-input (if (= 1 (length files))
                            (car files)
                          nil))
         (file (completing-read "file: " files nil nil initial-input))
         ;; shadow default-directory to root so filenames work without ../../
         (default-directory (fugitive-proj-root-or-current-dir)))
    ;; use synchronous shell-command so it finishes before we update status UI
    (shell-command (concat "git restore --staged " file)))
  ;; refresh hydra status UI
  (fugitive-quick-status))

(cl-defun fugitive-amend-last-commit-msg ()
  "Amend the last commit message."
  (interactive)
  ;; GUARD
  (unless (y-or-n-p "WARNING: If the last commit was pushed to a public remote you should abort this operation. To avoid incompatible history.
If you can force push without stepping on others toes, go ahead.
If you have not pushed the last commit yet, go ahead.
Proceed?")
    (cl-return-from fugitive-amend-last-commit-msg))

  ;; TODO: find a way to avoid 2 shell calls. 1 to get old msg, 1 to save new msg.
  (let* ((old-msg (string-trim-right (shell-command-to-string "git log -1 --pretty=%B")))
         (new-msg (read-string-from-buffer "new commit message:" old-msg)))
    ;; GUARD: read-string-from-buffer returns old-msg even if they abort via C-c C-k
    (when (string-equal new-msg old-msg)
      (message "Abort amend. Message not changed.")
      (cl-return-from fugitive-amend-last-commit-msg))
    ;; finally amend the commit message
    (fugitive-shell-command (concat "git commit --amend -m \"" new-msg "\"")
                            nil nil nil nil
                            t ; no echo. uses -m flag so long commit messages are
                              ; a part of the command itself, too big to echo.
                            )))



(defun fugitive-cmd-to-list (cmd)
  "Run a git command which returns a string list as output.
Convert the string-list to an elisp list."
  (let* ((str (shell-command-to-string cmd))
         (trimmed (string-trim-right str))
         ;; apostrophe's added on windows?
         (cleaned (string-replace "'" "" trimmed))
         (lst (string-split cleaned "\n")))
    ;; remove empty strings. the case when command produces no output.
    (cl-delete-if (lambda (str)
                    (string-equal str ""))
                  lst)))

(defun fugitive-remove-warnings (lst)
  "Remove warnings git injects to command output."
  (cl-remove-if (lambda (str)
                  (fugitive-str-starts-with-p str "warning: in the working copy of"))
                lst))

(defun fugitive-get-files-unstaged ()
  "Return a list of unstaged, modifed files."
  (fugitive-remove-warnings
   (fugitive-cmd-to-list "git diff --name-only")))

(defun fugitive-get-files-untracked ()
  "Return a list of untracked files."
  ;; must shadow `default-directory'. listing untracked files is very senstive to
  ;; current dir and will not list files if they are not in or under the current dir.
  (let ((default-directory (fugitive-proj-root-or-current-dir)))
    (fugitive-remove-warnings
     (fugitive-cmd-to-list "git ls-files --others --exclude-standard"))))

(defun fugitive-get-files-staged ()
  "Return a list of staged files."
  (fugitive-remove-warnings
   (fugitive-cmd-to-list "git diff --name-only --cached")))

(defun fugitive-get-remote-aliases ()
  "Return a list of remote alias names."
  (fugitive-cmd-to-list "git remote"))

(defun fugitive-get-branches-and-tags ()
  "Return a list of branches."
  (fugitive-cmd-to-list "git for-each-ref --format='%(refname:short)' refs/"))

(defun fugitive-get-branches ()
  "Return a list of branches."
  (fugitive-cmd-to-list "git for-each-ref --format='%(refname:short)' refs/heads/ refs/remotes/"))

(defun fugitive-get-branches-remote ()
  "Return a list of branches."
  (fugitive-cmd-to-list "git for-each-ref --format=%(refname:short) refs/remotes/"))

(defun fugitive-get-branches-local ()
  "Return a list of local branches."
  (fugitive-cmd-to-list "git for-each-ref --format='%(refname:short)' refs/heads/"))

(defun fugitive-get-curr-branch-str ()
  "Return the currently checked out branch name.
Returns \"HEAD\" if in a detached HEAD state."
  (string-trim-right
   (shell-command-to-string "git rev-parse --abbrev-ref HEAD"))
  ;; for git ver 2.22+. Will return "" instead of "HEAD" on detatched head state.
  ;; (string-trim-right
  ;;  (shell-command-to-string "git branch --show-current"))
  )

(defun fugitive-get-remote-for-branch (branch)
  "Return the configured remote for BRANCH.
Returns emtpy string if no remote (ie local only branch)."
  (string-trim-right
   (shell-command-to-string
    (format "git config branch.%s.remote"
            branch))))

(defun fugitive-get-tags ()
  "Return a list of tags."
  (fugitive-cmd-to-list "git for-each-ref --format=\"%(refname:short)\" refs/tags/"))

(defun fugitive-get-parent-commits-list (commit)
  "Return a list of parent commit hashes for COMMIT."
  (interactive)
  ;; need double quotes around hash to avoid breaker on Windows.
  ;; it doesn't like ^@ characters?
  (fugitive-cmd-to-list (format "git rev-parse \"%s^@\"" commit)))



;;;###autoload
(cl-defun fugitive-parent-commits-jump-to (&optional commit)
  "Jump to the parent commit of the specified COMMIT.
You may want to call this fn while in a log buffer, with point on a commit hash."
  (interactive)
  (let ((commit (or commit
                    (fugitive-hash-or-next-line))))

    ;; GUARD: no commit hash found on current line
    (when (null commit)
      (cl-return-from fugitive-parent-commits-jump-to))

    ;; so `fugitive-jump-back' (kbd C-c p) works to jump back.
    (push (point) fugitive-jump-stack)

    (let* ((parents (fugitive-get-parent-commits-list commit))
           ;; stop completing-read from sorting hashes.
           ;; from stack overflow post: https://emacs.stackexchange.com/questions/41801/how-to-stop-completing-read-ivy-completing-read-from-sorting
           (completion-table (lambda (string pred action)
                               (if (eq action 'metadata)
                                   '(metadata (display-sort-function . identity)
                                              (cycle-sort-function . identity))
                                 (complete-with-action
                                  action parents string pred))))
           ;; (par (completing-read "parent: " parents nil t))
           (par (if (or fugitive-auto-jump-to-first-parent
                        (= 1 (length parents)))
                    (car parents) ; skip completion
                  (completing-read "parent: " completion-table nil t)))
           ;; some log outputs only show 7 chars of the hash. which would mess up
           ;; searching on the complete hash. So substring search pattern to 7 chars.
           ;; TODO: 7 char search breaks if searching even shorter hases. 4 seems to be the minimum git log ever displays even if --abbrev=N is set lower.
           ;;       For now just keep searching the first 7 characters as it's a good trade off to mostly avoid false hash matches and most logs will display at least 7 chars anyway.
           (par-short (substring-no-properties par 0 7
                                               ))
           (found-p (re-search-forward par-short
                                       nil ; no bounds on search
                                       t ; do not trigger an error if no search match
                                       )))
      (if found-p
          (progn
            (backward-word) ; go to start of hash
            (xref-pulse-momentarily))
        ;; else, failure message
        (message "Failed to find hash %s. If your log was filtered to single file or folder that may be the reason the parent commit is not listed in the log buffer." par-short)))))

;; (length "f2db9fa3f") 9

;;;###autoload
(defun fugitive-parent-commits-jump-to-first (&optional commit)
  "Jump to the parent commit of the specified COMMIT.
You may want to call this fn while in a log buffer, with point on a commit hash.

Same as `fugitive-parent-commits-jump-to' but always choose the first parent
regardless of config var `fugitive-auto-jump-to-first-parent'."
  (interactive)
  ;; shadow var to t.
  (let ((fugitive-auto-jump-to-first-parent t))
    (fugitive-parent-commits-jump-to commit)))

(defun fugitive-jump-back ()
  "Jump back to previous position.

Intended to be used in a log buffer after jumping to a parent commit. To go back to previous position.

Git is not used to go navigate back to child commit. Instead a simple list of points
is pushed/popped before/after jumping."
  (interactive)
  (let ((p (pop fugitive-jump-stack)))
    (if (not (null p))
        (progn
          (goto-char p)
          (xref-pulse-momentarily))
      ;; else
      (message "No more jump backs."))))


;;;###autoload
(cl-defun fugitive-parent-commits (&optional commit)
  "Get the parent commit(s) of the specified COMMIT.
You may want to call this fn while in a log buffer, with point on a commit hash."
  (interactive)
  (let* ((commit (or commit
                     (fugitive-hash))))

    ;; GUARD: no commit hash found on current line
    (when (null commit)
      (message "commit hash is required.")
      (cl-return-from fugitive-parent-commits))

    ;; need double quotes around hash to avoid breaker on Windows.
    ;; it doesn't like ^@ characters?
    (let ((cmd (read-shell-command "cmd: " (format "git rev-parse \"%s^@\"" commit))))
      ;; TODO: doesn't work on windows. fix.
      ;; maybe issue with shell-command itself as the same cmd from git bash works
      (fugitive-shell-command cmd))))
;; first parent: git rev-parse commit^
;; nth parent: git rev-parse commit^1
;; all parents: git rev-parse commit^@


(defun fugitive-describe (&optional commit)
  "Call git describe to generate a special human friendly ref including the neartest tag.
You may want to call this fn while in a log buffer, with point on a commit hash."
  (interactive)
  (let ((commit (or commit
                    (fugitive-hash-or-next-line))))
    (when (not (null commit))
      ;; --tags is needed to consider light weight tags, not just annotaed tags.
      (fugitive-shell-command (concat "git describe --tags --candidates=10 " commit)
                              nil
                              t ; give a chance to modify command in minibuffer
                              ))))


(defvar fugitive-core-git-show-cmd "git show --stat -p --diff-merges=off --histogram --color-moved=zebra --pretty=format:\"%C(auto)%H%nParents: %p%nRefs: %D%n[38;5;74mAuthor:%C(auto) %an <%ae>%n        %C(auto)%ad%n[38;5;74mCommit:%C(auto) %cn <%ce>%n        %cd %n%n%w(0,3,3)%B\" --date=iso ")

;;;###autoload
(defun fugitive-show (&optional commit)
  "Show the specified COMMIT.
You may want to call this fn while in a log buffer, with point on a commit hash.

Give a C-u prefix arg for a more focused word based diff. Good for visuallizing certain kinds of diffs
where a small change is hard to see from an entire line.

Does not include diffs for merge commits as they tend to have large output, freezing/crashing Emacs."
  (interactive)
  (let ((commit (or commit
                    (fugitive-hash-or-next-line))))
    (when (not (null commit))
      ;; --stat. show the modified file summary with ++++/----
      ;; -m. show full merge commit diffs. not used for now, causes performance issue with huge diff content!
      ;; --first-parent means show diff between merge commit M to M~1. (what we always want for merge commits).
      ;;   NOTE: mabye use neither -m or --first-parent. avoiding diff in merge commit is even better performance.
      ;; -p forces diff output, even for merge commits? TODO: confirm this comment is correct.
      ;; --historgram. use the good diff algorithm.
      ;; --color-moved=zebra. special colors for moved text.
      (fugitive-shell-command (concat fugitive-core-git-show-cmd
                                      (if current-prefix-arg ; fn called with C-u prefix
                                          "--word-diff=color --word-diff-regex=. "
                                        "")
                                      commit
                                      (if (and fugitvie-limit-file-log-show-to-file
                                               bl-filename)
                                          (concat " -- " bl-filename)
                                        ""))
                              nil
                              ;; if filtering to 1 file, give user a chance to edit
                              (if (and fugitvie-limit-file-log-show-to-file
                                       bl-filename)
                                  t nil)))))




;; sample commit in Emacs repo to show colors for *moved* text to a different part of the file
;; git gives moved text special colors
;; git show 72022459a90

;; more refined diff. makes diffs very clear in some situations, but othertimes looks garbled
;; --word-diff=color --word-diff-regex=.

;; git show --pretty=format:"%C(auto)%H%n[38;5;74mAuthor:%C(auto) %an <%ae>%n        %C(auto)%ad%n[38;5;74mCommit:%C(auto) %cn <%ce>%n        %cd %n%n%B%n" --date=iso bbd0a345

(defun fugitive-show-merge-commit (&optional commit)
  "Like `fugitive-show' but output options tailored for merge commits.
Includes file list, but no diff."
  (interactive)
  (let ((commit (or commit
                    (fugitive-hash-or-next-line))))
    (when (not (null commit))
      (fugitive-shell-command (concat "git show --stat --pretty=format:\"%C(auto)%H%nParents: %p%nRefs: %D%n[38;5;74mAuthor:%C(auto) %an <%ae>%n        %C(auto)%ad%n[38;5;74mCommit:%C(auto) %cn <%ce>%n        %cd %n%n%w(0,3,3)%B\" --date=iso " commit)))))

(defun fugitive-show-merge-commit-long (&optional commit)
  "Like `fugitive-show-merge-commit' but include diff.
Often diff output size is reasonable and won't freeze/crash Emacs.

Give a C-u prefix arg for a more focused word based diff. Good for visuallizing certain kinds of diffs
where a small change is hard to see from an entire line."
  (interactive)
  (let ((commit (or commit
                    (fugitive-hash-or-next-line))))
    (when (not (null commit))
      (fugitive-shell-command (concat "git show --stat -p --diff-merges=first-parent --histogram --color-moved=zebra --pretty=format:\"%C(auto)%H%nParents: %p%nRefs: %D%n[38;5;74mAuthor:%C(auto) %an <%ae>%n        %C(auto)%ad%n[38;5;74mCommit:%C(auto) %cn <%ce>%n        %cd %n%n%w(0,3,3)%B\" --date=iso "
                                      (if current-prefix-arg ; fn called with C-u prefix
                                          "--word-diff=color --word-diff-regex=. "
                                        "")
                                      commit
                                      (if (and fugitvie-limit-file-log-show-to-file
                                               bl-filename)
                                          (concat " -- " bl-filename)
                                        ""))
                              nil
                              ;; if filtering to 1 file, give user a chance to edit
                              (if (and fugitvie-limit-file-log-show-to-file
                                       bl-filename)
                                  t nil)))))


;; unused at the moment
(defun fugitive-merge-commit-p (commit)
  "Return t if commit is a merge commit. ie has multiple parents."
  (let* ((parents (fugitive-get-parent-commits-list commit))
         (merge-p (> (length parents) 1))) ; if more than 1 parent
    merge-p))

;; TODO: verify this works as expected when git-delta is not installed.
;;       I have git-delta installed which may affect the log output.
(defun fugitive-guess-log-output-type (cmd)
  "Attempt to guess the log output type of a git log CMD.
Once the log output type is known it's easier to search for the commit hash
via a regex.

There are a few types of log output:

`normal' via: git log.
Commit hashes are prefixed by \"^commit \".

`normal-one-line' via: git log --oneline
Commit hashes are are the first item on each line, no prefix.

`graph' via: git log --graph
Commit hashes are prefixed by \"*.+commit \".

`graph-one-line' via: git log --graph --oneline
Commit hashes are prefixed by a star, wild card range, then the hash (no commit text).
  \"*.+ \"
"
  (let* ((oneline-p (string-match "--oneline" cmd))
         (graph-p (string-match "--graph" cmd)))
    (cond ((and oneline-p graph-p) 'graph-one-line)
          (graph-p 'graph)
          (oneline-p 'normal-one-line)
          (t 'normal))))

;; TODO: clean up the logic/flow. it's a bit convoluted and grew from trial/error
(cl-defun fugitive-hash ()
  "In a log buffer, search for commit hash on current line, return hash.
If no hash found return nil."
  (interactive)
  (save-excursion
    (let* ((case-fold-search t) ; case insensitive search
           (line-end (progn
                       (move-end-of-line 1)
                       (point)))
           (line-start (move-beginning-of-line 1))
           ;; handle both graph and traditioanl log formats
           (found-log-header-p (or (re-search-forward "commit"
                                                   (+ line-start (length "commit"))
                                                   t ; don't error on no match
                                                   )
                                   (re-search-forward "\* "
                                                   line-end
                                                   t ; don't error on no match
                                                   )
                                   (re-search-forward "\*-" ; occurs in octupus merges
                                                   line-end
                                                   t ; don't error on no match
                                                   )
                                   ))
           ;; assumes hash is the first thing after the star "*" or "commit"
           (found-hash-p (re-search-forward "[0-9a-fA-F]+"
                                            line-end
                                            t ; don't error on no match
                                            )))

      ;; special handling for `normal-one-line' log outputs
      (when (eq fugitive-log-type 'normal-one-line)
        ;; hash is very first thing on line, no prefix.
        (move-beginning-of-line 1)
        (let ((found-hash-p (re-search-forward "[0-9a-fA-F]+"
                                               (+ line-start 7) ; 7 digit hash minimum
                                               t ; don't error on no match
                                               )))
          (if found-hash-p
              (progn
                (backward-word)
                (cl-return-from fugitive-hash (thing-at-point 'symbol 'no-properties)))
            ;; else
            (cl-return-from fugitive-hash nil))))

      (unless found-log-header-p
        (cl-return-from fugitive-hash nil))
      (if found-hash-p
          (progn
            (backward-word)
            (thing-at-point 'symbol 'no-properties))
        ;; else
        nil))))

(defun fugitive-hash-or-next-line ()
  "Same as `fugitive-hash'.
But if no hash found on current line, goto `next-line' as a side effect."
  (interactive)
  (let ((hash (fugitive-hash)))
    (when (null hash)
      (next-line))
    hash))



(defcustom fugitive-external-terminal-executable
  (cond ((eq system-type 'windows-nt) "C:/Program Files/Git/git-bash.exe"
         ;; (concat "C:/Users/" (user-login-name) "/AppData/Local/Programs/Git/git-bash.exe")
         )
        ((eq system-type 'gnu/linux) "x-terminal-emulator --working-directory=.") ; TODO: test this
        ((eq system-type 'darwin) "iTerm.app" ;"Terminal.app"
         )
        (t nil))
  "External terminal program. Useful for cases where git requires interaction.")


;;;###autoload
(defun fugitive-open-external-terminal ()
  "Open extern terminal program.
Useful for cases where git requires interaction.
For example: git commit, git add -p, git add -i, etc."
  (interactive)
  ;; shadow `process-environment' so persmissions, .bashrc, etc work on MS-windows.
  (let* ((process-environment (if fugitive-juggle-home-env-var-p
                                  (cons fugitive-home-env-var process-environment)
                                ;; else just use process-environment as-is
                                process-environment))
         ;; git bash for windows opens to `default-directory'. shadow it with proj root.
         (default-directory (fugitive-proj-root-or-current-dir)))
    (cond ((eq system-type 'windows-nt)
           (start-process "fugitive-extern-term"
                          nil ;;(fugitive-new-output-buffer)
                          fugitive-external-terminal-executable))
          ((eq system-type 'gnu/linux)
           (start-process "fugitive-extern-term"
                          nil ;;(fugitive-new-output-buffer)
                          fugitive-external-terminal-executable))
          ((eq system-type 'darwin)
           (start-process "app-launcher" nil "open" "-a"
                          fugitive-external-terminal-executable
                          "." ; current dir. `default-directory' seems to overrirde this
                          ))
          (t
           (message "Terminal open not supported on your system.")))))


(defun fugitive-proj-root-or-current-dir ()
  "Return the project root directory.
If project not detected return current dir."
  (let* ((proj (project-current nil))
         (in-proj? (not (null proj)))
         (dir (if in-proj?
                  (project-root proj)
                default-directory)))
    dir))






(defvar fugitive-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-n") #'fugitive-parent-commits-jump-to)
    map))

;; (define-derived-mode fugitive-log-mode special-mode "fugitive-log"
;;   "Mode for the log results buffer.
;; Mostly just to support key binds."
;;   :lighter " fugi-log"
;;   :keymap (let ((map (make-sparse-keymap)))
;;             ;; No default bindings for now. User will choose them.
;;             map)
;;   ;; (read-only-mode 1) ; inherit this from special-mode
;;   )

(define-minor-mode fugitive-log-mode
  "Mode for the log results buffer.
Mostly just to support key binds."
  :lighter " fugi-log"
  :keymap (let ((map (make-sparse-keymap)))
            ;; No default bindings for now. User will choose them.
            map)
  ;; (read-only-mode 1)
  )

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; branch stuff
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(defun fugitive-branch-list ()
  "Branch list command with more info displayed."
  (interactive)
  (fugitive-shell-command
   "git branch -vv " nil
   t ;force read to allow more options like (--all, -r) to be entered
   ))

(defun fugitive-trim-remote (long-branch-name)
  "Helper fn.  Trim origin/ prefix from a full remote branch name."
  (string-join (cdr (string-split long-branch-name "/")) "/"))

(cl-defun fugitive-branch-push-new ()
  "Push a new local only branch to the remote."
  (interactive)
  (let ((remotes (fugitive-get-remote-aliases)))
    ;; GUARD. must have a remote.
    (when (length= remotes 0)
      (message "No remote configured. Abort.")
      (cl-return-from fugitive-branch-push-new))
    ;; select remote
    (let* ((remote (completing-read "remote: " remotes nil t
                                    (if (= (length remotes) 1)
                                        (car remotes) ; 1 remote, pre-select it.
                                      nil)))
           (branches-local (fugitive-get-branches-local))
           (branches-remote (mapcar #'fugitive-trim-remote
                                    (fugitive-cmd-to-list (concat "git for-each-ref --format=%(refname:short) refs/remotes/" remote))))
           (branches-local-only (cl-set-difference branches-local
                                                   branches-remote
                                                   :test #'string-equal)))
      ;; GUARD. there must be a branch that does not exist on the remote yet.
      (when (length= branches-local-only 0)
        (message "All branches have a correspoding remote branch. Abort.")
        (cl-return-from fugitive-branch-push-new))
      ;; select branch
      (let* ((branch (completing-read "branch: " branches-local-only nil t))
             (cmd (concat "git push -u " remote " " branch)))
        (fugitive-shell-command cmd nil t)))))

;; delete branch from remote
(cl-defun fugitive-branch-delete-on-remote ()
  "Delete a branch from a remote."
  (interactive)
  (let ((remotes (fugitive-get-remote-aliases)))
    ;; GUARD. must have a remote.
    (when (length= remotes 0)
      (message "No remote configured. Abort.")
      (cl-return-from fugitive-branch-delete-on-remote))
    ;; select remote
    (let* ((remote (completing-read "remote: " remotes nil t
                                    (if (= (length remotes) 1)
                                        (car remotes) ; 1 remote, pre-select it.
                                      nil)))
           (branches (fugitive-cmd-to-list (concat "git for-each-ref --format=%(refname:short) refs/remotes/" remote)))
           (long-branch (completing-read "branch: " branches nil t))
           ;; strip "remote/" prefix off long-branch
           (branch (string-join (cdr (string-split long-branch "/")) "/"))
           (cmd (concat "git push " remote " --delete " branch)))
      (fugitive-shell-command cmd nil t))))

;; delete stale remote tracking branches not on server. Occurs when
;; someone else deletes a branch on the remote.
(cl-defun fugitive-branch-delete-remote-tracking ()
  "Delete remote tracking branches that do not exist on the remote server.

Remote tracking branches are safe to auto-delete. Because if a branch was
deleted on the server it no longer makes sense to have a remote tracking
branch. Ideally run a git fetch first."
  (interactive)
  (let ((remotes (fugitive-get-remote-aliases)))
    ;; GUARD. must have a remote.
    (when (length= remotes 0)
      (message "No remote configured. Abort.")
      (cl-return-from fugitive-branch-delete-remote-tracking))
    (let* ((remote (completing-read "remote: " remotes nil t
                                    (if (= (length remotes) 1)
                                        (car remotes) ; 1 remote, pre-select it.
                                      nil)))
           (cmd (concat "git remote prune " remote)))
      (fugitive-shell-command cmd nil t))))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; tag stuff
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; NOTE: for tag create, use the commmand line.

(defun fugitive-tag-list ()
  "List tags. Sort version nums as if they are numbers not strings."
  (interactive)
  ;; sample: "--sort=-v:refname" for descending.
  ;; (fugitive-shell-command "git tag -l --sort=-v:refname" nil t)
  (fugitive-shell-command "git tag -l --sort=v:refname" nil t))

(cl-defun fugitive-tag-push ()
  "Push tag to a remote."
  (interactive)
  (let ((remotes (fugitive-get-remote-aliases)))
    ;; GUARD. must have a remote.
    (when (length= remotes 0)
      (message "No remote configured. Abort.")
      (cl-return-from fugitive-tag-push))
    ;; select remote
    (let* ((remote (completing-read "remote: " remotes nil t
                                    (if (= (length remotes) 1)
                                        (car remotes) ; 1 remote, pre-select it.
                                      nil)))
           (tags (fugitive-get-tags))
           (tag (completing-read "tag: " tags nil t)))
      (fugitive-shell-command (concat "git push " remote " " tag)
                              nil
                              t ;give user a chance to edit
                              ))))

(defun fugitive-tag-delete-local ()
  "Delete a tag."
  (interactive)
  (let* ((tags (fugitive-get-tags))
         (tag (completing-read "tag: " tags nil t)))
    (fugitive-shell-command (concat "git tag -d " tag)
                            nil
                            t ;give user a chance to edit
                            )))

(cl-defun fugitive-tag-delete-remote ()
  "Delete a tag on the remote.
For performance, do not attempt to list remote tags as that's a network op."
  (interactive)
  (let ((remotes (fugitive-get-remote-aliases)))
    ;; GUARD. must have a remote.
    (when (length= remotes 0)
      (message "No remote configured. Abort.")
      (cl-return-from fugitive-tag-delete-remote))
    ;; select remote
    (let* ((remote (completing-read "remote: " remotes nil t
                                    (if (= (length remotes) 1)
                                        (car remotes) ; 1 remote, pre-select it.
                                      nil)))
           ;; performance: Avoid network trip to list remote tags.
           ;; (tag (read-string "tag: "))
           (tags (fugitive-get-tags))
           (tag (completing-read "tag: " tags nil
                                 nil ;don't require match as tag may have been deleted locally already
                                 )))
      (fugitive-shell-command (concat "git push --delete " remote " " tag)
                              nil
                              t ;give user a chance to edit
                              ))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; hash completion helpers.
;;; not used. exists for documentation purposes for now.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(defun fugitive-get-hashes ()
  ;; --all flag to get hashes not in current branch. useful for cherry-pick or diff
  (fugitive-cmd-to-list (concat "git log --all --format=\"%h\" -n " fugitive-default-n-log-limit)))

(defun fugitive-select-hash ()
  (interactive)
  ;; don't sort hashes during completion. already sorted by graph chain recency.
  (let* ((completions-sort nil)
         (hashes (fugitive-get-hashes)))
    (completing-read "rev: " hashes nil nil)))

(defun fugitive-get-all-revs ()
  "Get recent hashes, tags, branches. And HEAD.
Intended for user interaciton with `completing-read'."
  (let ((hashes (fugitive-get-hashes))
        (branches-n-tags (fugitive-get-branches-and-tags)))
    (cons "HEAD" (append branches-n-tags hashes))))

(defun fugitive-select-rev (&optional prompt all-revs)
  "Select from recent hashes, tags, branches.
Free form input accepted too for hashes not in recent list."
  (interactive)
  ;; don't sort hashes during completion. already sorted by graph chain recency.
  (let* ((completions-sort nil))
    (when (null prompt)
      (setq prompt "rev: "))
    (when (null all-revs)
      (setq all-revs (fugitive-get-all-revs)))
    (completing-read prompt all-revs nil nil)))


(defvar fugitive-zero-width-space (string 65279)
  "Git output (at least on windows) injects this hidden char when dumping file contents.
Will trim it off.")

(defun fugitive-file-ediff ()
  "Compare working file (current-buffer) to hash version."
  (interactive)
  (let ((buff-working (current-buffer))
        (buff-hash (fugitive-new-output-buffer))
        (filename (fugitive-curr-filename))
        (hash (fugitive-select-rev)))
    (shell-command (concat "git show " hash ":./" filename) buff-hash)
    ;; git file dump output (at least on windows) injects an invisible char at
    ;; the start. trim it off as it ediff dectects it.
    (with-current-buffer buff-hash
      (replace-string fugitive-zero-width-space "" nil 1 2))
    (ediff-buffers buff-hash buff-working)))

(defun fugitive-file-ediff-any ()
  "Compare a file (manually selected) between 2 versions."
  (interactive)
  (let* (;; shadow default-directory so file paths work
         (default-directory (fugitive-proj-root-or-current-dir))
         (filename (fugitive-select-file))
         (buff-rev1 (fugitive-new-output-buffer))
         (buff-rev2 (fugitive-new-output-buffer))
         (all-revs (fugitive-get-all-revs)) ; for completing-read selection
         (rev1 (fugitive-select-rev "rev1: " all-revs))
         (rev2 (fugitive-select-rev "rev2: " all-revs)))
    (shell-command (concat "git show " rev1 ":./" filename) buff-rev1)
    (shell-command (concat "git show " rev2 ":./" filename) buff-rev2)
    ;; git file dump output (at least on windows) injects an invisible char at
    ;; the start. trim it off as it ediff dectects it.
    (with-current-buffer buff-rev1
      (replace-string fugitive-zero-width-space "" nil 1 2))
    (with-current-buffer buff-rev2
      (replace-string fugitive-zero-width-space "" nil 1 2))
    (ediff-buffers buff-rev1 buff-rev2)))

;; "git ls-files --full-name --exclude-standard --"
(defun fugitive-select-file ()
  "Select a file from the git repo.
Suggest current buffer file for faster selection."
  (interactive)
  ;; (fugitive-curr-filename)
  (let* (;; shadow default-directory to root so all filenames are included
         (default-directory (fugitive-proj-root-or-current-dir))
         ;; (curr-filename (buffer-file-name))
         (files (fugitive-cmd-to-list "git ls-files --full-name --exclude-standard")))
    ;; (push curr-filename files)
    ;; select file
    (let ((completing-read-function #'ivy-completing-read)
          ;; dynamically shadow ivy completion style to ignore order.
          (ivy-re-builders-alist '((t . ivy--regex-ignore-order)))
          ;; taller ivy window. -4 so scrolling doesn't go off screen.
          ;; (ivy-height (- (window-height) 4))
          )
      (completing-read "file: " files nil t))))


(cl-defun fugitive-pop-last-n-commits-as-unstaged ()
  "Use git reset to pop the last N commits (1 by default).
But keep the changes as unstaged in the working directory.

Careful if you pop merge commits the separate commits within it are lost and
will only exist as unstaged mods in the working dir! The N goes back
first-parent-style, so if a merge commit had 100 commits, they would all
fall under that 1 step back."
  (interactive)
  ;; GUARD
  (unless (y-or-n-p "WARNING: about to use reset, a history destroying command.
Proceed?")
    ;; abort
    (cl-return-from fugitive-pop-last-n-commits-as-unstaged))

  (fugitive-shell-command "git reset HEAD~1" nil
                          t ;give user a chance to edit
                          ))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; worktrees. associates each worktree folder with a branch.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(defcustom fugitive-worktree-style 'worktree-dir
  "How to organize work tree folders.
`worktree-dir': worktree created in projName_worktrees/branchName.
`sibling-folder' worktree created as a silbing to root project. projName_branchName")

(cl-defun fugitive-worktree-create ()
  "Create a new worktree from a branch."
  (interactive)
  ;; keep it simple, only list local branches. Can prepare a branch as a
  ;; pre-step if needed.
  (let* ((local-branches (fugitive-get-branches-local))
         (branch (completing-read "branch: " local-branches nil nil))
         (exists-p (member-ignore-case branch local-branches))
         (exist-branch (car exists-p))
         (case-match-p (string-equal branch exist-branch)))
    ;; GUARD: no empty string for branch name.
    (when (string-empty-p (string-trim branch))
      (print "Abort. Branch name required.")
      (cl-return-from fugitive-worktree-create))
    ;; GUARD: if existing branch, ensure upper/lower case matches.
    (when (and exists-p (not case-match-p))
      ;; `message' does not work with cl-return-from. use print for now.
      (print (format "Abort. case mismatch: %s %s."
                     branch exist-branch))
      (cl-return-from fugitive-worktree-create))

    (let* ((proj (project-current nil))
           (in-proj? (not (null proj)))
           (root-dir (when in-proj? (project-root proj))))
      ;; GUARD: must be inside a git repo. NOTE: this is an imperfect guard.
      ;; it's not checking if in a git repo, just project.el's concpet of proj.
      ;; TODO: Maybe add a real git repo guard later.
      (when (not in-proj?)
        (print "Abort. Not in a git repo.")
        (cl-return-from fugitive-worktree-create))
      ;; determine folder name for the worktree.
      (let* ((parent-dir (expand-file-name "../" root-dir)) ; up 1 level.
             (folder-name (car (nreverse (string-split (directory-file-name root-dir) "/"))))
             ;; choose between the 2 styles of worktree folder organization.
             (new-folder-name (if (eq fugitive-worktree-style 'worktree-dir)
                                  (concat parent-dir folder-name "_worktrees/" branch)
                                ;; else sibling-folder style
                                (concat parent-dir folder-name "_" branch)))
             ;; different git command for exsiting branch or new branch
             (cmd (if exists-p
                      (concat "git worktree add " new-folder-name " " branch)
                    (concat "git worktree add -b " branch " " new-folder-name))))
        (fugitive-shell-command cmd nil t)))))


(defun fugitive-worktree-remove ()
  "Remove a git worktree"
  (interactive)
  (let* ((str-list (fugitive-cmd-to-list "git worktree list"))
         (folders (mapcar (lambda (str)
                            (car (string-split str)))
                          str-list))
         (folder (completing-read "dir: " folders
                                  nil t (car folders)))
         (cmd (concat "git worktree remove " folder)))
    (fugitive-shell-command cmd nil t)))

(defun fugitive-worktree-list ()
  "List git worktrees."
  (interactive)
  (fugitive-shell-command "git worktree list"))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; commit
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun fugitive-kill-buffer ()
  "Tailored for killing junk output buffers.
We don't just want to kill the buffer, but restore window locations too."
  (interactive)
  (quit-window t))

(defun fugitive-diff-staged ()
  "Show diff of staged files to be commited."
  (interactive)
  (fugitive-shell-command "git diff --cached --patch-with-stat --color"))

(defun fugitive-diff-staged-char-based ()
  "Show diff of staged files to be commited."
  (interactive)
  (fugitive-shell-command "git diff --word-diff=color --word-diff-regex=. --cached --patch-with-stat --color"))

(define-minor-mode fugitive-commit-msg-mode
  "Mode for entering commit message text.
Mostly just to support key binds."
  :lighter " fugi-commit"
  :keymap (let ((map (make-sparse-keymap)))
            (define-key map (kbd "C-c C-c") #'fugitive-commit-buffer-msg)
            (define-key map (kbd "C-c C-k") #'fugitive-kill-buffer)
            (define-key map (kbd "C-c d") #'fugitive-diff-staged)
            (define-key map (kbd "C-c e") #'fugitive-diff-staged-char-based)
            (define-key map (kbd "C-c t") #'auto-fill-mode)
            map)
  ;; enable useful settings for writing a commit message
  (setq-local show-trailing-whitespace t)
  (progn ; automatically inject newlines in commit message
    (setq-local fill-column 72)
    (auto-fill-mode 1))
  (progn ; avoid auto indent when newline is injected
    (electric-indent-mode 0)
    (setq-local adaptive-fill-mode nil
                fill-prefix "") ; must be empty string, not nil
    ;; prevent evil's "o" key from indenting when injeting newline.
    (setq-local evil-auto-indent nil)))

;; TODO: handle git's configured msg comment. just hardcoding the default # for now.
(defconst fugitive-commit-scissors "# ------------------------ >8 ------------------------"
  "Special flag in a git commit message to truncate/ignore everything below it from the
commited message.")

;; TODO: highlight line 2 in red. to discourage entering content there.
;; TODO: make git respect the scissors with -m flag. right now cutting it off myself.
;; TODO: try avoiding the -m flag, run git commit with running emacs as $editor. maybe
;;       it will resolve the scissor issue. may also avoid issues where configured
;;       comment is not "#".
;;       look into package with-editor, but trying to avoid reliance on emacsclient
;;       and with-editor may require it's use.
;; TODO: bug. commit sometimes fails. maybe becuase not in the root folder?
(cl-defun fugitive-commit ()
  "Commit workflow. Spawn a buffer to enter commit message."
  (interactive)
  (let ((b (fugitive-new-output-buffer)))
    (switch-to-buffer-other-window b)

    ;; get staged diff text
    (shell-command "git diff --cached --patch-with-stat --color" b)
    (let ((diff-txt (with-current-buffer b
                      (buffer-substring-no-properties (point-min) (point-max)))))
      ;; GUARD: there must be changes to commit
      (when (length= diff-txt 0)
        (message "No staged changes to commit.")
        (quit-window t) ; (kill-buffer b)
        (cl-return-from fugitive-commit))

      (goto-char (point-min)) ; beggining
      (insert "\n\n")
      (insert fugitive-commit-scissors)
      (insert "\n")
      ;; (shell-command "git diff --cached --color" b)

      (xterm-color-colorize-buffer)
      ;; give the scissors a comment face. must be run after xterm-color-colorize-buffer.
      (goto-line 3)
      (let* ((ov (make-overlay (pos-bol) (pos-eol) b t t)))
        (overlay-put ov 'face 'font-lock-comment-face))
      ;; put cursor at beggining of buffer
      (goto-char (point-min)))

    (fugitive-commit-msg-mode) ; for key binds

    ;; Show a header with useful key bind info. Like `org-src-mode' does.
    (set (make-local-variable 'header-line-format)
         (substitute-command-keys
          (format
           "Commit: \\[fugitive-commit-buffer-msg]  Abort: \\[fugitive-kill-buffer]  Diff: \\[fugitive-diff-staged]  DiffChar: \\[fugitive-diff-staged-char-based] ToggleAutoFill: \\[auto-fill-mode]")))))

(cl-defun fugitive-commit-buffer-msg ()
  "Run git commit using text in buffer.
Only call from buffer of mode `fugitive-commit-msg-mode' spawned by `fugitive-commit'."
  (interactive)
  (let ((b (current-buffer)))
    ;; TODO: guard for mode fugitive-commit-msg-mode
    ;; GUARD: suggest a blank line 2
    (with-current-buffer b
      (goto-line 2)
      (let ((line2-blank-p (= (line-beginning-position) (line-end-position))))
        (unless line2-blank-p
          (unless (y-or-n-p "Line 2 is not blank. Proceed anyway?")
            (cl-return-from fugitive-commit-buffer-msg)))))
    ;; grab text and commit
    (let ((msg (with-current-buffer b
                 (buffer-substring-no-properties (point-min) (point-max)))))
      (setq msg (substring-no-properties msg
                                         0
                                         (string-search fugitive-commit-scissors msg)))
      (fugitive-shell-command (concat "git commit --cleanup=scissors -m \"" msg "\"")
                              nil nil nil nil
                              t ; no echo. uses -m flag so long commit messages are
                                        ; a part of the command itself, too big to echo.
                              )
      (quit-window t (get-buffer-window b)))))



(defcustom fugitive-warn-stage-all-commit-p t
  "When t warn about the dangers of `fugitive-commit-all'.
Prompt user before proceeding.")

(cl-defun fugitive-commit-all ()
  "Same as `fugitive commit', but stage everything first.
Careful, it's usually best to carefully stage/craft your commit. But when you
want this you want it."
  (interactive)
  ;; GUARD: warn user staging all then commit is a heavy handed operation.
  (when fugitive-warn-stage-all-commit-p
    (if (y-or-n-p "WARNING: Really stage all and commit?")
        ;; avoid subsequent warning prompts after user confirms.
        (setq fugitive-warn-stage-all-commit-p nil)
      ;; else abort
      (cl-return-from fugitive-commit-all)))

  (shell-command "git add .")
  (fugitive-commit))


(defun fugitive-force-push ()
  "Force push with all the safety options."
  (interactive)
  (fugitive-shell-command "git push --force-with-lease --force-if-includes" nil t))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Sample commmands. May convert to a helper fn later
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; # search log message for 2 words. OR style
;; git log --grep="word1" --grep="word2"

;; # search log message for 2 words. AND style
;; git log --grep="word1" --grep="word2" --all-match


;; ;; test
;; (let* ((default-directory "~/.emacs.d/notElpaYolo/magit"))
;;   (fugitive-get-branches))

;; (defun fugitive-log ()
;;   "View git log output in an Emacs buffer."
;;   (interactive)
;;   (fugitive-shell-command "git log -n 3"
;;                           (get-buffer-create fugitive-buff-name)))

;; (defun fugitive-branch ()
;;   (interactive)
;;   (fugitive-shell-command "git branch -r"
;;                           (get-buffer-create fugitive-buff-name)))


(provide 'fugitive)

;;; fugitive.el ends here