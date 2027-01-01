;;; herald.el --- Status board for AI agents running in Rex (rexel) -*- lexical-binding: t; -*-

;; Author: Luke Jewers
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, processes

;;; Commentary:

;; Tracks Claude Code, Codex, Pi and Antigravity CLI sessions running in
;; Rex terminal blocks via rexel (built on ghostel).  Every Rex terminal
;; gets a REX_BLOCK environment variable from the Rex server.  Claude
;; Code, Codex and Pi hooks run bin/herald-hook, and Antigravity
;; reports through bin/herald-statusline, sending lifecycle events
;; back to Emacs with emacsclient (or through Rex's client action API on
;; remote servers).  Agents show up in a board buffer, a mode-line
;; lighter and notifications.  See README.md.

;;; Code:

(require 'cl-lib)
(require 'project)
(require 'seq)
(require 'server)
(require 'subr-x)
(require 'hl-line)
(require 'tabulated-list)

(defvar ghostel-title)
(defvar ghostel-annotation-function)
(defvar ghostel-buffer-name-function)
(defvar rexel-block-mode-hook)
(defvar rexel-environment)
(defvar rexel-kill-buffer-action)
(defvar rexel-autostart-server)
(declare-function ghostel--on-user-input "ghostel")
(declare-function rexel-block-p "rexel" (&optional buffer))
(declare-function rexel-block-id "rexel" (&optional buffer))
(declare-function rexel-session-id "rexel" (&optional buffer))
(declare-function rexel-host "rexel" (&optional buffer))
(declare-function rexel-block-buffer "rexel" (block-id))
(declare-function rexel-connected-hosts "rexel" ())
(declare-function rexel-known-hosts "rexel" ())
(declare-function rexel-connect "rexel" (host &optional callback))
(declare-function rexel-start-server "rexel" ())
(declare-function rexel-request "rexel" (target method &optional payload callback))
(declare-function rexel-show-block "rexel" (host session-id block-id &optional action))
(declare-function rexel-define-action "rexel" (name function &rest properties))
(declare-function rexel-remove-action "rexel" (name))
(declare-function rexel--annotation "rexel" ())
(declare-function magit-toplevel "magit-git" (&optional directory))
(declare-function magit-status-setup-buffer "magit-status" (&optional directory))

(defgroup herald nil
  "Status board for AI agents running in Rex via rexel."
  :group 'tools
  :prefix "herald-")

(defcustom herald-notify-statuses '(blocked done)
  "Statuses that call `herald-notify-function' when an agent enters them."
  :type '(set (const blocked) (const done) (const working) (const idle)))

(defcustom herald-notify-function #'herald-notify-message
  "Function called with a `herald-agent' that needs attention.
It is only called when the agent's buffer is not in the selected window."
  :type 'function)

(defcustom herald-buffer-name "*herald*"
  "Name of the board buffer."
  :type 'string)

(defcustom herald-control-child-frame t
  "Whether `herald-control' shows the board in a child frame on GUI frames.
A child frame overlays the top of the frame instead of splitting the
agent's window, so opening and closing the board does not resize the
agent's terminal or make it redraw.  Ignored on terminal frames."
  :type 'boolean)

(defcustom herald-refresh-interval 10
  "Seconds between redraws of the board while it is shown.
The redraw keeps the Since column current between agent events.  Nil
redraws only when an agent reports something."
  :type '(choice (const :tag "Only on agent events" nil) number))

(defcustom herald-start-server t
  "Whether `herald-mode' starts the Emacs server for emacsclient."
  :type 'boolean)

(defcustom herald-agent-commands '(("claude" "claude")
                                       ("codex" "codex")
                                       ("pi" "pi")
                                       ("agy" "agy"))
  "Agents `herald-launch' can start.
Each element is (NAME PROGRAM ARGS...).  PROGRAM is run by the Rex
server through your shell's environment, without shell parsing (see
`herald-interactive-shell')."
  :type '(alist :key-type (string :tag "Name")
                :value-type (repeat :tag "Program and arguments" string)))

(defcustom herald-default-agent nil
  "Name of the agent `herald-launch' starts without prompting.
Must match a key in `herald-agent-commands'.  When nil,
`herald-launch' asks which agent to start each time."
  :type '(choice (const :tag "Ask each time" nil)
                 (string :tag "Agent name")))

(defcustom herald-load-integrations t
  "Whether `herald-launch' loads herald's agent integrations itself.
When non-nil, Claude Code gets this checkout as a plugin with
--plugin-dir, Codex gets bin/herald-hook as its hooks with -c, Pi
gets pi/herald.ts with -e and the Antigravity CLI gets
bin/herald-statusline as its status line with --settings, so
launched agents report to the board without installing anything.  Codex
runs a hook only once you have trusted it, which it asks about the first
time.
Turn this off if you have installed the integrations and do not want
them loaded twice."
  :type 'boolean)

(defcustom herald-claude-statusline t
  "Whether `herald-launch' wraps Claude Code's status line.
When non-nil, and `herald-load-integrations' is too, Claude Code
runs bin/herald-statusline as its status line command.  That reports
the model and how much of the context window is used to the board, then
runs the status line command from your Claude settings, if any, so the
status line looks the same as before."
  :type 'boolean)

(defcustom herald-launch-ask-name t
  "Whether `herald-launch' always asks for a name for the new agent.
The name goes in the buffer name, as \"*pi: project (NAME)*\", to tell
agents in the same project apart.  An empty answer leaves it out.  When
nil, `herald-launch' asks only with two prefix arguments."
  :type 'boolean)

(defcustom herald-interactive-shell t
  "Whether `herald-launch' reads interactive shell startup files.
When non-nil, Rex sets `interactive' on the terminal block so the shell
running the agent also reads interactive startup files such as ~/.zshrc
or ~/.bashrc (picking up variables like EDITOR and VISUAL).  When nil,
only the login shell's startup files are read."
  :type 'boolean)

(defcustom herald-host nil
  "Label of the Rex server `herald-launch' uses by default.
Nil means this machine's Rex server, as in `rexel-host'.  For a TRAMP
directory, a known server matching its host is used when available."
  :type '(choice (const :tag "This machine" nil) string))

(defcustom herald-session-function #'herald-project-session-label
  "Function returning the Rex session label for a launched agent.
Called with DIRECTORY, the agent's launch directory.  The default names
the session after the project directory, matching `rexel-project', so
each project has one session with a tab per agent.  When nil, or when
it returns nil or \"\", each launch creates a new session whose label
the server chooses."
  :type '(choice (function-item herald-project-session-label)
                 (const :tag "New session per launch" nil)
                 function))

(defconst herald--root
  (file-name-directory (or load-file-name buffer-file-name default-directory))
  "Directory holding herald.el and its agent integrations.")

(defface herald-blocked '((t :inherit error))
  "Face for agents waiting on you.")

(defface herald-done '((t :inherit success))
  "Face for agents that finished while you were elsewhere.")

(defface herald-working '((t :inherit warning))
  "Face for agents that are working.")

(defface herald-idle '((t :inherit shadow))
  "Face for idle agents.")

(cl-defstruct (herald-agent (:constructor herald-agent-create))
  id buffer status message cwd changed context-tokens context-percent model pid
  transcript title)

(defvar herald--agents (make-hash-table :test #'equal)
  "Agents keyed by REX_BLOCK ID.")

(defvar herald--pending-launches (make-hash-table :test #'equal)
  "Launch metadata and early events for Rex blocks still attaching.
Keyed by REX_BLOCK ID; each value is an alist with `buffer-name',
`launch-directory' and `events'.")

(defvar-local herald--launch-directory nil
  "Directory the agent in this buffer was launched in.")
(put 'herald--launch-directory 'permanent-local t)

(defun herald--status-rank (status)
  "Return STATUS's sort rank, lowest for most in need of attention."
  (pcase status
    ('blocked 0)
    ('done 1)
    ('working 2)
    ('idle 3)
    (_ 4)))

(defconst herald--blocking-notifications
  '(nil "permission_prompt" "worker_permission_prompt" "ui_prompt")
  "Notification types that mean the agent is waiting on you.
Claude Code also notifies for things that need nothing from you, such
as a finished login or an answered MCP question.  nil is for agents that
send no type; ui_prompt is Pi's.")

(defconst herald--agy-working-states '("working" "tool_use" "reviewing")
  "Antigravity CLI agent states in which the agent is busy.")

(defun herald--agy-status (event previous)
  "Return the status implied by Antigravity status line EVENT, or nil.
PREVIOUS is the agent's status before EVENT, nil for a new agent.  The
status line says only what the agent is doing now, so going from busy
to idle means it has finished.  nil leaves the status as it is."
  (let ((state (alist-get 'agent_state event)))
    (cond ((alist-get 'tool_confirmation_pending event) 'blocked)
          ((member state herald--agy-working-states) 'working)
          ((memq previous '(working blocked))
           (and (member state '("idle" "error")) 'done))
          ((not previous) 'idle))))

(defun herald--event-status (event &optional previous)
  "Return the status implied by hook EVENT, or nil to ignore it.
EVENT is an alist parsed from Claude Code or Codex hook input, or from
the Antigravity CLI's status line, which needs PREVIOUS, the agent's
status before EVENT.  The status `ended' means the session is over."
  (pcase (alist-get 'hook_event_name event)
    ("AgyState" (herald--agy-status event previous))
    ("SessionStart" 'idle)
    ("UserPromptSubmit" 'working)
    ((or "PostToolUse" "PostToolUseFailure")
     (unless (alist-get 'agent_id event) 'working))
    ("PermissionRequest" 'blocked)
    ("Notification" (and (member (alist-get 'notification_type event)
                                 herald--blocking-notifications)
                         'blocked))
    ((or "Stop" "StopFailure") 'done)
    ("Interrupt" 'idle)
    ;; After /clear or /resume the same process starts a new session.
    ("SessionEnd" (unless (member (alist-get 'reason event) '("clear" "resume"))
                    'ended))))

(defun herald--report-event (id event)
  "Record parsed hook or status line EVENT for the Rex block ID.
Returns t if the agent is tracked once EVENT is recorded, changed or
not, so the status line stops sending the same report."
  (let* ((agent (gethash id herald--agents))
         (buffer (herald--buffer-for-id id agent))
         (pending (and (not buffer) (gethash id herald--pending-launches))))
    (if pending
        ;; Block was just launched and is still attaching; replay once
        ;; its buffer opens so early SessionStart events are never lost.
        (progn
          (push event (alist-get 'events pending))
          (puthash id pending herald--pending-launches)
          t)
      (let ((status (herald--event-status
                     event (and agent (herald-agent-status agent)))))
        (unless (herald--foreign-p agent event)
          (let ((changed nil))
            (when status
              (setq changed (herald--update id agent status event)
                    agent (gethash id herald--agents)))
            (when (and agent (herald--update-info agent event))
              (setq changed t))
            (when changed
              (herald--refresh)))
          (and agent t))))))

(defun herald-report (id json)
  "Record the hook or status line event JSON for the Rex block ID.
Called by bin/herald-hook and bin/herald-statusline through
emacsclient.  Returns t if the agent is tracked once JSON is recorded,
changed or not, so the status line stops sending the same report."
  (let ((event (json-parse-string json :object-type 'alist
                                  :null-object nil :false-object nil)))
    (herald--report-event id event)))

(defun herald--action-report (args call)
  "Handle a `herald.report' Rexel client action with ARGS and CALL.
Used when bin/herald-send reports over Rex's control connection,
such as from a remote Rex server."
  (let ((id (or (alist-get 'id args) (alist-get 'block_id call)))
        (event (alist-get 'event args)))
    (when (and (stringp id) (listp event))
      (herald--report-event id event))))

(defun herald--agent-remote-p (agent)
  "Return non-nil if AGENT's buffer is on a remote Rex server."
  (when-let* ((buffer (and agent (herald-agent-buffer agent)))
              ((buffer-live-p buffer)))
    (or (and (fboundp 'rexel-host) (rexel-host buffer) t)
        (and (file-remote-p (buffer-local-value 'default-directory buffer)) t))))

(defun herald--foreign-p (agent event)
  "Return non-nil if EVENT is not from AGENT.
Programs the agent runs inherit its terminal's REX_BLOCK, so an agent
it starts, such as `claude -p', reports under the same ID.  EVENT's
pid tells them apart.  A new process takes over the ID once the
agent's own process has exited."
  (when-let* ((own (and agent (herald-agent-pid agent)))
              (pid (alist-get 'pid event))
              ((not (herald--agent-remote-p agent))))
    (and (/= pid own) (process-attributes own) t)))

(defun herald--display-text (value)
  "Return VALUE, a string, safe to show on one line, or nil if not a string.
Control characters, line breaks included, and bidirectional formatting
characters become spaces.  Agents, and the programs and models behind
them, choose titles and messages, and these characters could otherwise
break the board's rows or reorder what it shows."
  (and (stringp value)
       (replace-regexp-in-string
        "[\u0000-\u001f\u007f-\u009f\u061c\u200e\u200f\u202a-\u202e\u2066-\u2069]"
        " " value t t)))

(defun herald--update-info (agent event)
  "Record the model and context use in EVENT for AGENT.
EVENT carries them as model_name, context_tokens and context_percent,
any of which may be null when unknown.  A SessionStart event without
the context fields clears the context use.  Also records EVENT's
title, for agents that set no terminal title, and its
transcript_path, which the board does not show.  Returns non-nil if
that changed anything shown on the board."
  (let ((model (assq 'model_name event))
        (tokens (assq 'context_tokens event))
        (percent (assq 'context_percent event))
        (title (assq 'title event))
        (transcript (alist-get 'transcript_path event))
        (changed nil))
    (when (stringp transcript)
      (setf (herald-agent-transcript agent) transcript))
    (cl-macrolet ((set-text (place field)
                    `(when ,field
                       (let ((text (herald--display-text (cdr ,field))))
                         (unless (equal ,place text)
                           (setf ,place text
                                 changed t))))))
      (set-text (herald-agent-title agent) title)
      (set-text (herald-agent-model agent) model))
    (when (or tokens percent
              (equal (alist-get 'hook_event_name event) "SessionStart"))
      (unless (and (eql (herald-agent-context-tokens agent) (cdr tokens))
                   (eql (herald-agent-context-percent agent) (cdr percent)))
        (setf (herald-agent-context-tokens agent) (cdr tokens)
              (herald-agent-context-percent agent) (cdr percent)
              changed t)))
    changed))

(defun herald--block-id (&optional buffer)
  "Return the Rex block ID of BUFFER, or the current buffer, or nil."
  (when (fboundp 'rexel-block-id)
    (rexel-block-id (or buffer (current-buffer)))))

(defun herald--buffer-for-id (id &optional agent)
  "Return the live buffer whose Rex block is ID, or nil."
  (let ((known (and agent (herald-agent-buffer agent))))
    (if (and (buffer-live-p known)
             (equal (herald--block-id known) id))
        known
      (when (fboundp 'rexel-block-buffer)
        (rexel-block-buffer id)))))

(defun herald--buffer-agent (&optional buffer)
  "Return the agent in BUFFER, or the current buffer, or nil."
  (when-let* ((id (herald--block-id (or buffer (current-buffer)))))
    (gethash id herald--agents)))

(defun herald--watching-p (buffer)
  "Return non-nil if BUFFER is shown in the selected window."
  (eq buffer (window-buffer (selected-window))))

(defun herald--update (id agent status event)
  "Set the agent in Rex block ID to STATUS, using details from hook EVENT.
AGENT is the existing `herald-agent' for ID, or nil.  Returns
non-nil if anything shown on the board changed; the caller redraws the
board."
  (let ((buffer (herald--buffer-for-id id agent)))
    (if (or (eq status 'ended) (not buffer))
        (when agent
          (remhash id herald--agents)
          t)
      (let* ((changed (not agent))
             (agent (or agent
                        (puthash id (herald-agent-create :id id)
                                 herald--agents)))
             (watching (herald--watching-p buffer))
             (status (if (and (eq status 'done) watching) 'idle status))
             (old-message (herald-agent-message agent)))
        (with-current-buffer buffer
          (setq-local ghostel-annotation-function #'herald--annotation))
        (setf (herald-agent-buffer agent) buffer
              (herald-agent-pid agent) (or (alist-get 'pid event)
                                               (herald-agent-pid agent)))
        (when-let* ((cell (assq 'cwd event)))
          (let ((cwd (and (stringp (cdr cell)) (cdr cell))))
            (unless (equal (herald-agent-cwd agent) cwd)
              (setf (herald-agent-cwd agent) cwd)
              (setq changed t))))
        (let ((status-changed (herald--set-status agent status
                                                      (alist-get 'message event))))
          (when (or status-changed
                    (not (equal old-message (herald-agent-message agent))))
            (setq changed t))
          (when (and status-changed
                     (memq status herald-notify-statuses)
                     (not watching))
            (funcall herald-notify-function agent)))
        changed))))

(defun herald--set-status (agent status &optional message)
  "Set AGENT to STATUS, and return non-nil if that changed its status.
MESSAGE says what a blocked agent is waiting for; other statuses
have none."
  (setf (herald-agent-message agent) (and (eq status 'blocked)
                                              (herald--display-text message)))
  (unless (eq status (herald-agent-status agent))
    (setf (herald-agent-status agent) status
          (herald-agent-changed agent) (float-time))
    t))

(defun herald--note-input (&rest _)
  "Update the agent in this buffer for the key being sent to it.
Runs after `ghostel--on-user-input', which ghostel calls for every
key it sends to the terminal.  Claude Code runs no hook when you
interrupt a turn, so Esc or C-c sets a blocked or working agent idle,
and any other key sets a blocked agent working, as you have answered
its prompt.  The agent's next hook event overrides either guess."
  (when-let* ((agent (herald--buffer-agent))
              (status (herald-agent-status agent))
              (new (if (or (eq this-command 'ghostel-send-C-c)
                           (memq last-command-event '(escape 27 3)))
                       (and (memq status '(blocked working)) 'idle)
                     (and (eq status 'blocked) 'working)))
              ((herald--set-status agent new)))
    (herald--refresh)))

(defun herald--status-face (status)
  "Return the face for STATUS."
  (pcase status
    ('blocked 'herald-blocked)
    ('done 'herald-done)
    ('working 'herald-working)
    (_ 'herald-idle)))

(defun herald--status-label (agent)
  "Return AGENT's status as a propertized string."
  (let ((status (herald-agent-status agent)))
    (propertize (symbol-name status) 'face (herald--status-face status))))

(defun herald--agent-live-p (agent)
  "Return non-nil if AGENT's buffer has not been killed."
  (buffer-live-p (herald-agent-buffer agent)))

(defun herald--agent-launch-directory (agent)
  "Return the directory AGENT was launched in."
  (let ((buffer (herald-agent-buffer agent)))
    (or (buffer-local-value 'herald--launch-directory buffer)
        (buffer-local-value 'default-directory buffer))))

(defun herald--agent-cwd-label (agent)
  "Return AGENT's working directory for display, or the empty string."
  (herald--display-text (abbreviate-file-name (or (herald-agent-cwd agent) ""))))

(defconst herald--generic-titles '("Claude Code" "pi")
  "Terminal titles that say nothing about what the agent is doing.")

(defun herald-notify-message (agent)
  "Echo that AGENT needs attention."
  (message "%s%s: %s%s"
           (buffer-name (herald-agent-buffer agent))
           (let ((title (herald--agent-title agent)))
             (if (or (string-empty-p title) (member title herald--generic-titles))
                 ""
               (format " (%s)" (herald--truncate title))))
           (herald--status-label agent)
           (if-let* ((text (herald-agent-message agent)))
               (concat " - " text)
             "")))

(defun herald--agent< (a b)
  "Return non-nil if agent A needs attention before agent B."
  (let ((rank-a (herald--status-rank (herald-agent-status a)))
        (rank-b (herald--status-rank (herald-agent-status b))))
    (if (= rank-a rank-b)
        (< (herald-agent-changed a) (herald-agent-changed b))
      (< rank-a rank-b))))

(defun herald--sorted-agents ()
  "Return agents with live buffers, most in need of attention first."
  (sort (seq-filter #'herald--agent-live-p
                    (hash-table-values herald--agents))
        #'herald--agent<))

(defvar herald--lighter ""
  "Cached mode-line lighter for `herald-mode'.")

(defun herald--mode-line ()
  "Return the mode-line lighter for `herald-mode'."
  (let ((blocked 0) (done 0))
    (maphash (lambda (_id agent)
               (when (herald--agent-live-p agent)
                 (pcase (herald-agent-status agent)
                   ('blocked (cl-incf blocked))
                   ('done (cl-incf done)))))
             herald--agents)
    (let ((parts (delq nil
                       (list (when (> blocked 0)
                               (propertize (format "%d blocked" blocked)
                                           'face 'herald-blocked))
                             (when (> done 0)
                               (propertize (format "%d done" done)
                                           'face 'herald-done))))))
      (if parts
          (concat " [" (string-join parts ", ") "]")
        ""))))

(defun herald--format-age (seconds)
  "Return SECONDS as a short age such as 42s, 5m, 3h or 2d."
  (let ((seconds (max 0 (floor seconds))))
    (cond ((< seconds 60) (format "%ds" seconds))
          ((< seconds 3600) (format "%dm" (/ seconds 60)))
          ((< seconds 86400) (format "%dh" (/ seconds 3600)))
          (t (format "%dd" (/ seconds 86400))))))

(defun herald--clean-title (title)
  "Return the topic in terminal TITLE, or \"\" if it has none.
Claude Code starts its title with a spinner or \"✳\", which this
drops.  Pi's title is \"π - NAME - DIR\", or \"π - DIR\" until the
session has a name, so this returns NAME or \"\"."
  (cond ((not (stringp title)) "")
        ((string-match "\\`\\(?:π\\|pi\\) - \\(.+\\)\\'" title)
         (string-join (butlast (split-string (match-string 1 title) " - ")) " - "))
        (t (replace-regexp-in-string "\\`[^[:alnum:][:space:]]\\{1,2\\} +" "" title))))

(defun herald--agent-title (agent)
  "Return the terminal title of AGENT's buffer, or the empty string.
The Antigravity CLI sets no terminal title, and Codex's is only the
name of its directory, so without one this is the conversation title
the agent reported, if any."
  (let ((title (herald--clean-title
                (herald--display-text
                 (with-current-buffer (herald-agent-buffer agent)
                   (and (boundp 'ghostel-title) ghostel-title))))))
    (if (or (string-empty-p title)
            (equal title (file-name-nondirectory
                          (directory-file-name (herald--agent-directory agent)))))
        (or (herald-agent-title agent) "")
      title)))

(defun herald--truncate (string)
  "Return STRING cut to 40 columns, to keep a notification short."
  (truncate-string-to-width string 40 nil nil t))

(defun herald--agent-summary (agent)
  "Return what AGENT is blocked on, or else its terminal title."
  (or (herald-agent-message agent) (herald--agent-title agent)))

(defun herald--annotation ()
  "Return the current buffer's agent status for ghostel/rexel buffer pickers.
The value of `ghostel-annotation-function' in tracked buffers.  When
rexel reports a non-live stream state, includes it alongside the status."
  (let ((agent (herald--buffer-agent))
        (rex-state (and (fboundp 'rexel--annotation) (rexel--annotation))))
    (cond ((and agent rex-state)
           (format "%s (%s)" (herald--status-label agent) rex-state))
          (agent (herald--status-label agent))
          (t rex-state))))

(defun herald--format-tokens (tokens)
  "Return TOKENS as a short count such as 812, 52k or 1.2M."
  (cond ((< tokens 1000) (format "%d" tokens))
        ((< tokens 999500) (format "%dk" (round tokens 1000)))
        (t (format "%.1fM" (/ tokens 1e6)))))

(defun herald--format-context (agent)
  "Return AGENT's context use such as \"52k 26%\", or the empty string."
  (let ((tokens (herald-agent-context-tokens agent))
        (percent (herald-agent-context-percent agent)))
    (string-join (delq nil (list (and (numberp tokens) (herald--format-tokens tokens))
                                 (and (numberp percent) (format "%d%%" (round percent)))))
                 " ")))

(defconst herald--directory-width 20
  "Width of the board's Directory column.")

(defconst herald--list-format
  `[("Status" 8 nil)
    ("Buffer" 32 nil)
    ("Model" 14 nil)
    ("Context" 9 nil)
    ("Directory" ,herald--directory-width nil)
    ("Since" 6 nil)
    ("Title" 0 nil)]
  "Column specification for `herald-list-mode'.")

(defvar herald--board-stale nil
  "Non-nil if agents changed while the board buffer was hidden.")

(defun herald--truncate-left (string width)
  "Return STRING cut from the left to WIDTH columns, marked with \"…\".
For a directory, the end of the path says most."
  (let ((length (string-width string)))
    (if (<= length width)
        string
      (concat "…" (truncate-string-to-width string length (- length (1- width)))))))

(defun herald--entry (agent)
  "Return the `tabulated-list-entries' entry for AGENT."
  (list (herald-agent-id agent)
        (vector (herald--status-label agent)
                (buffer-name (herald-agent-buffer agent))
                (or (herald-agent-model agent) "")
                (herald--format-context agent)
                (herald--truncate-left (herald--agent-cwd-label agent)
                                           herald--directory-width)
                (herald--format-age (- (float-time) (herald-agent-changed agent)))
                (herald--agent-summary agent))))

(defun herald--populate ()
  "Fill `tabulated-list-entries' with the current agents."
  (setq tabulated-list-entries (mapcar #'herald--entry (herald--sorted-agents))))

(defun herald--redraw-board (board)
  "Refill the rows of BOARD, the board buffer."
  (setq herald--board-stale nil)
  (with-current-buffer board
    (when (derived-mode-p 'herald-list-mode)
      (herald--populate)
      ;; From the board's window, if it is shown, so that the window's
      ;; point stays on the same agent when another window is selected.
      (save-selected-window
        (when-let* ((window (get-buffer-window board 'visible)))
          (select-window window 'norecord))
        (tabulated-list-print t)
        ;; hl-line moves its overlay only after a command, not a redraw.
        (when hl-line-mode
          (hl-line-highlight))))))

(defun herald--board ()
  "Return the board buffer, set up and filled with the current agents."
  (let ((board (get-buffer-create herald-buffer-name)))
    (with-current-buffer board
      ;; Re-enter the mode if the column layout changed after reloading.
      (unless (and (derived-mode-p 'herald-list-mode)
                   (equal tabulated-list-format herald--list-format))
        (herald-list-mode)))
    (herald--redraw-board board)
    board))

(defun herald--refresh ()
  "Redraw the board if visible, fit its window, and update mode lines."
  (let ((lighter (herald--mode-line)))
    (unless (equal lighter herald--lighter)
      (setq herald--lighter lighter)
      (force-mode-line-update t)))
  (when-let* ((board (get-buffer herald-buffer-name)))
    (if-let* ((windows (get-buffer-window-list board nil 'visible)))
        (progn
          (herald--redraw-board board)
          ;; Not a split control screen's board, as resizing it would resize
          ;; the agent's terminal below, and the agent would redraw its screen.
          ;; A child-frame board overlays the terminal, so it can safely refit.
          (dolist (window windows)
            (cond
             ((window-parameter window 'herald-popup)
              (herald--fit-board window))
             ((and (window-parameter window 'herald-control)
                   (herald--control-frame-p (window-frame window)))
              (let ((frame (window-frame window)))
                (herald--fit-control-frame frame (frame-parent frame)))))))
      (setq herald--board-stale t))))

(defvar herald--refresh-timer nil
  "Timer that redraws the board while it is shown.")

(defun herald--refresh-tick ()
  "Redraw the board if it is shown; stop the timer once it is killed.
Only agent events add or remove rows, so this leaves the popup's size
alone, in case you have resized it."
  (let ((board (get-buffer herald-buffer-name)))
    (cond ((not board) (herald--stop-refresh-timer))
          ((get-buffer-window board 'visible) (herald--redraw-board board)))))

(defun herald--stop-refresh-timer ()
  "Stop redrawing the board on a timer."
  (when herald--refresh-timer
    (cancel-timer herald--refresh-timer)
    (setq herald--refresh-timer nil)))

(defun herald--fit-board (window &optional divisor)
  "Shrink or grow WINDOW to fit the board, up to 1/DIVISOR of the frame.
DIVISOR defaults to 2, for half the frame."
  (fit-window-to-buffer window (/ (frame-height (window-frame window))
                                  (or divisor 2))))

(defconst herald--agent-display-action
  (append display-buffer--same-window-action '((category . comint)))
  "How `herald-launch' and `herald-switch-to-agent' show an agent.")

(defun herald--line-agent ()
  "Return the live agent on the current line of the board, or nil."
  (when-let* ((agent (gethash (tabulated-list-get-id) herald--agents))
              ((herald--agent-live-p agent)))
    agent))

(defun herald--agent-lines (pred)
  "Return the starts of the board's lines whose agent satisfies PRED, in order."
  (let ((lines nil))
    (save-excursion
      (goto-char (point-min))
      (while (not (eobp))
        (when-let* ((agent (herald--line-agent))
                    ((funcall pred agent)))
          (push (point) lines))
        (forward-line 1)))
    (nreverse lines)))

(defun herald--needs-attention-p (agent)
  "Return non-nil if AGENT is blocked or has finished."
  (memq (herald-agent-status agent) '(blocked done)))

(defun herald--list-agent ()
  "Return the live agent on the current line of the board."
  (or (herald--line-agent)
      (user-error "No agent on this line")))

(defun herald--list-buffer ()
  "Return the buffer of the live agent on the current line of the board."
  (herald-agent-buffer (herald--list-agent)))

(defun herald-list-kill ()
  "Kill the agent on the current line, after confirming.
Closes its Rex block on the server even when `rexel-kill-buffer-action'
is not `close'."
  (interactive)
  (herald-kill (herald--list-buffer)))

(defun herald--control-target ()
  "Return the agent window below the board, if this is the control screen."
  (let ((window (window-parameter nil 'herald-control)))
    (and (window-live-p window) window)))

(defun herald--select-window (window)
  "Select WINDOW, moving input focus when it is on another frame."
  (let ((from (selected-frame))
        (to (window-frame window)))
    (cond
     ((herald--control-redirected-frame-p to)
      (let ((parent (frame-parent to)))
        (when (frame-live-p parent)
          (unless (or (eq from parent) (eq from to))
            (select-frame-set-input-focus parent))
          (select-frame to)
          (redirect-frame-focus parent to))))
     ((herald--control-redirected-frame-p from)
      (herald--clear-control-focus-redirect from)
      (if (eq to (frame-parent from))
          (select-frame to)
        (select-frame-set-input-focus to)))
     ((not (eq from to))
      (select-frame-set-input-focus to)))
    (select-window window)))

(defun herald--leave-board ()
  "Select the window that things picked from the board should show in.
From the control screen's board, select the window below it and return
non-nil.  From the board popup, close it, going back to the window it
was called from.  Elsewhere, do nothing."
  (if-let* ((target (herald--control-target)))
      (progn (herald--select-window target) t)
    (when (window-parameter nil 'herald-popup)
      (quit-window))
    nil))

(defun herald--show-agent (buffer &optional action)
  "Show agent BUFFER and select its window, never in the board's window.
From the control screen's board, show it in the window below the
board.  From the board popup, close the popup first.  Otherwise, or
after closing the popup, call `pop-to-buffer' with ACTION."
  (if (herald--leave-board)
      (progn
        (set-window-buffer nil buffer)
        ;; As `pop-to-buffer' would, so callers can go on in BUFFER.
        (set-buffer buffer))
    (pop-to-buffer buffer action)))

(defun herald-list-next-attention ()
  "Move to the next agent that is blocked or done, wrapping around."
  (interactive)
  (let ((lines (herald--agent-lines #'herald--needs-attention-p)))
    (if (not lines)
        (message "No agents need attention")
      (goto-char (or (seq-find (lambda (pos) (> pos (line-end-position))) lines)
                     (car lines))))))

(defun herald-list-transcript ()
  "Show the transcript of the agent on the current line, at its end.
On the control screen, show it in the window below the board.  In the
transcript, \\[herald-transcript-toggle] goes to the agent."
  (interactive)
  (let ((buffer (herald--open-transcript
                 (herald--list-buffer))))
    (herald--show-agent buffer display-buffer--same-window-action)
    ;; After display, which may restore the window's old point.
    (goto-char (point-max))))

(defun herald--remote-path (buffer path)
  "Return PATH qualified with BUFFER's TRAMP prefix if BUFFER is remote."
  (let ((prefix (and (buffer-live-p buffer)
                     (file-remote-p (buffer-local-value 'default-directory buffer)))))
    (if (and prefix (stringp path) (not (file-remote-p path)))
        (concat prefix path)
      path)))

(defun herald--agent-directory (agent)
  "Return AGENT's working directory, or else where it was launched."
  (let ((cwd (herald-agent-cwd agent)))
    (if cwd
        (herald--remote-path (herald-agent-buffer agent) cwd)
      (herald--agent-launch-directory agent))))

(defun herald--open-in-agent-directory (open)
  "Call OPEN with the current line's agent's directory, off the board.
On the control screen, what OPEN shows goes in the window below the
board; from the popup, in the window the board was called from."
  (let ((directory (file-name-as-directory
                    (herald--agent-directory (herald--list-agent)))))
    (herald--leave-board)
    ;; Here, like RET, though from a terminal Magit uses another window,
    ;; which on the control screen is the board.
    (let ((display-buffer-overriding-action '(display-buffer-same-window)))
      (funcall open directory))))

(defun herald-list-status ()
  "Show the version control status of the current line's agent's directory.
That is Magit's status buffer when Magit is installed and the directory
is in a Git repository, and otherwise Dired.  On the control screen,
show it in the window below the board."
  (interactive)
  (herald--open-in-agent-directory
   (lambda (directory)
     (if (and (require 'magit nil t)
              (magit-toplevel directory))
         (magit-status-setup-buffer directory)
       (dired directory)))))

(defun herald-list-dired ()
  "Show the current line's agent's directory in Dired.
On the control screen, show it in the window below the board."
  (interactive)
  (herald--open-in-agent-directory #'dired))

(defconst herald--buffer-name-regexp
  "\\`\\*\\(.+?\\)\\(?: (\\(.*\\))\\)?\\*\\(?:<[0-9]+>\\)?\\'"
  "Matches an agent buffer's name, \"*AGENT: PROJECT (NAME)*\".
Group 1 is \"AGENT: PROJECT\" and group 2 is NAME, if it has one.")

(defun herald--agent-buffer-name (base name)
  "Return the buffer name for an agent with BASE \"AGENT: PROJECT\" and NAME.
NAME is left out when it is nil or blank."
  (let ((name (and name (string-trim name))))
    (if (and name (not (string-empty-p name)))
        (format "*%s (%s)*" base name)
      (format "*%s*" base))))

(defun herald--split-agent-buffer-name (buffer)
  "Return (BASE . NAME) from agent BUFFER's name.
This is the reverse of `herald--agent-buffer-name'.  NAME is nil if
the buffer has none."
  (let ((old (buffer-name buffer)))
    (if (string-match herald--buffer-name-regexp old)
        (cons (match-string 1 old) (match-string 2 old))
      (cons (string-trim old "\\*" "\\*") nil))))

(defun herald-list-rename (buffer name)
  "Give agent BUFFER the name NAME, as `herald-launch' would have.
A blank NAME takes the name off.  Interactively, rename the agent on
the current line."
  (interactive
   (let ((buffer (herald--list-buffer)))
     (list buffer
           (read-string "Name (empty for none): "
                        (cdr (herald--split-agent-buffer-name buffer))))))
  (herald-rename buffer name))

(defun herald-list-visit ()
  "Switch to the agent on the current line.
On the control screen, show it in the window below the board and
select that window."
  (interactive)
  (herald--show-agent (herald--list-buffer)
                          display-buffer--same-window-action))

(defun herald-list-display ()
  "Show the agent on the current line in another window, staying here.
On the control screen, show it in the window below the board."
  (interactive)
  (let ((buffer (herald--list-buffer)))
    (if-let* ((target (herald--control-target)))
        (set-window-buffer target buffer)
      (display-buffer buffer '(nil (inhibit-same-window . t))))))

(defun herald-list-launch ()
  "Launch a new agent, like `herald-launch'.
The project defaults to that of the agent on the current line.  On the
control screen, the new agent shows in the window below the board."
  (interactive)
  (let* ((agent (herald--line-agent))
         (default-directory (if agent
                                (herald--agent-launch-directory agent)
                              default-directory)))
    (call-interactively #'herald-launch)))

(defun herald-list-quit ()
  "Close the board.
On the control screen, close the board window and select the window
below it."
  (interactive)
  (if-let* ((target (herald--control-target)))
      (let ((board (current-buffer))
            (board-window (selected-window)))
        (herald--close-control-board board-window)
        (bury-buffer board)
        (herald--select-window target))
    (quit-window)))

(defvar-keymap herald-list-mode-map
  :parent tabulated-list-mode-map
  "RET" #'herald-list-visit
  "a" #'herald-list-launch
  "N" #'herald-list-next-attention
  "t" #'herald-list-transcript
  "v" #'herald-list-status
  "j" #'herald-list-dired
  "r" #'herald-list-rename
  "o" #'herald-list-display
  "C-o" #'herald-list-display
  "k" #'herald-list-kill
  "q" #'herald-list-quit)

(define-derived-mode herald-list-mode tabulated-list-mode "Herald"
  "Major mode for the agent board."
  (setq tabulated-list-format herald--list-format)
  (setq tabulated-list-padding 1)
  (hl-line-mode 1)
  (add-hook 'tabulated-list-revert-hook #'herald--populate nil t)
  (add-hook 'kill-buffer-hook #'herald--delete-control-frames nil t)
  (tabulated-list-init-header)
  (when (and herald-refresh-interval (not herald--refresh-timer))
    (setq herald--refresh-timer
          (run-with-timer herald-refresh-interval herald-refresh-interval
                          #'herald--refresh-tick))))

;;;###autoload
(defun herald ()
  "Pop up the agent board at the bottom of the frame, like `bs-show'.
Visiting an agent closes the board and shows the agent in the window
it was called from.  Customize `display-buffer-alist' to place the
board elsewhere."
  (interactive)
  (let ((board (herald--board)))
    (if-let* ((window (herald--control-board-window)))
        (herald--select-window window)
      (let* ((windows (window-list nil 'no-minibuf))
             (window (display-buffer board '((display-buffer-reuse-window
                                              display-buffer-at-bottom)
                                             (window-height . herald--fit-board)))))
        (when window
          (unless (memq window windows)
            (set-window-parameter window 'herald-popup t))
          (select-window window))))))

;;; Control screen

(defun herald--control-frame-p (frame)
  "Return non-nil if FRAME is a `herald-control' child frame."
  (and (frame-live-p frame)
       (frame-parameter frame 'herald-control-frame)
       t))

(defun herald--control-parent-frame (&optional frame)
  "Return the top-level frame for FRAME's control screen."
  (let ((frame (or frame (selected-frame))))
    (if (herald--control-frame-p frame)
        (or (frame-parent frame) frame)
      frame)))

(defun herald--control-cached-frame (&optional parent)
  "Return any live control board child frame for PARENT, visible or hidden."
  (let ((parent (herald--control-parent-frame parent)))
    (seq-find (lambda (frame)
                (and (herald--control-frame-p frame)
                     (eq (frame-parent frame) parent)))
              (frame-list))))

(defun herald--control-child-frame (&optional parent)
  "Return the live active control board child frame for PARENT, or nil."
  (when-let* ((frame (herald--control-cached-frame parent)))
    (when (and (frame-parameter frame 'herald-control-active)
               (frame-visible-p frame))
      frame)))

(defun herald--control-use-child-frame-p (&optional frame)
  "Return non-nil if `herald-control' should use a child frame on FRAME."
  (and herald-control-child-frame
       (display-graphic-p frame)))

(defun herald--control-redirect-focus-p (&optional frame)
  "Return non-nil if control child frames on FRAME should use redirected focus.
On PGTK, child frames are GTK widgets inside the parent frame's
GtkWindow.  Moving GTK focus onto a child frame prevents
`select-frame-set-input-focus' from returning widget focus to the parent
(`pgtk_focus_frame' returns early after presenting the outer GtkWindow)
and leaves no widget focused when `make-frame-invisible' hides the child,
stopping all keyboard input.  Keeping `no-accept-focus' on the child and
routing input via `redirect-frame-focus' keeps GTK focus on the parent."
  (let ((frame (or frame (selected-frame))))
    (and (frame-live-p frame)
         (eq (framep-on-display frame) 'pgtk))))

(defun herald--control-redirected-frame-p (frame)
  "Return non-nil if FRAME is a control child frame using redirected focus."
  (and (herald--control-frame-p frame)
       (frame-parameter frame 'no-accept-focus)
       t))

(defun herald--clear-control-focus-redirect (frame)
  "Clear focus redirection from FRAME's parent when it points through FRAME."
  (when (frame-live-p frame)
    (let ((parent (frame-parent frame)))
      (when (and (frame-live-p parent)
                 (memq (frame-focus parent) (list frame parent)))
        (redirect-frame-focus parent nil)))))

(defun herald--control-board-window (&optional frame)
  "Return the control screen's board window for FRAME, or nil."
  (let* ((parent (herald--control-parent-frame frame))
         (child (herald--control-child-frame parent))
         (child-win (and child (frame-root-window child))))
    (or (and child-win
             (window-parameter child-win 'herald-control)
             child-win)
        (seq-find (lambda (window) (window-parameter window 'herald-control))
                  (window-list parent 'no-minibuf)))))

(defun herald--attach-control-other-window (parent)
  "Route `other-window' on PARENT's windows to include the control board."
  (when (frame-live-p parent)
    (dolist (window (window-list parent 'no-minibuf))
      (unless (window-parameter window 'other-window)
        (set-window-parameter window 'other-window
                              #'herald--control-other-window)))))

(defun herald--detach-control-other-window (parent)
  "Remove herald's `other-window' routing from PARENT's windows."
  (when (frame-live-p parent)
    (dolist (window (window-list parent 'no-minibuf))
      (when (eq (window-parameter window 'other-window)
                #'herald--control-other-window)
        (set-window-parameter window 'other-window nil)))))

(defun herald--hide-control-frame (frame)
  "Hide control child FRAME for reuse and clean up its parent frame."
  (when (frame-live-p frame)
    (let ((parent (frame-parent frame))
          (board-window (frame-root-window frame))
          (was-selected (eq frame (selected-frame)))
          (redirected (herald--control-redirected-frame-p frame)))
      (set-frame-parameter frame 'herald-control-active nil)
      (when (window-live-p board-window)
        (set-window-parameter board-window 'herald-control nil)
        (set-window-parameter board-window 'herald-control-configuration nil))
      (herald--clear-control-focus-redirect frame)
      (make-frame-invisible frame)
      (herald--detach-control-other-window parent)
      (when (and was-selected (frame-live-p parent))
        (if redirected
            (select-frame parent)
          (select-frame-set-input-focus parent))))))

(defun herald--delete-control-frame (frame)
  "Delete control child FRAME and clean up its parent frame."
  (let ((parent (and (frame-live-p frame) (frame-parent frame)))
        (was-selected (eq frame (selected-frame)))
        (redirected (herald--control-redirected-frame-p frame)))
    (herald--clear-control-focus-redirect frame)
    (when (frame-live-p frame)
      (delete-frame frame))
    (herald--detach-control-other-window parent)
    (when (and was-selected redirected (frame-live-p parent))
      (select-frame parent))))

(defun herald--delete-control-frames ()
  "Delete all control child frames."
  (dolist (frame (frame-list))
    (when (herald--control-frame-p frame)
      (herald--delete-control-frame frame))))

(defun herald--control-other-window (count &optional all-frames)
  "Select another window, cycling between the control board and parent frame.
Used as the `other-window' window parameter while the control board is
displayed in a child frame."
  (let* ((parent (herald--control-parent-frame))
         (board (unless all-frames (herald--control-board-window parent)))
         (windows (and board
                       (cons board
                             (seq-remove #'window-no-other-p
                                         (window-list parent 'no-minibuf))))))
    (if (and windows (> (length windows) 1))
        (let* ((idx (or (cl-position (selected-window) windows) 0))
               (next (nth (mod (+ idx count) (length windows)) windows)))
          (herald--select-window next)
          nil)
      (unless board
        (herald--detach-control-other-window parent))
      (let ((ignore-window-parameters t))
        (other-window count all-frames)))))

(defun herald--close-control-board (board-window)
  "Close control screen BOARD-WINDOW, hiding its child frame if any."
  (when (window-live-p board-window)
    (let ((frame (window-frame board-window)))
      (if (herald--control-frame-p frame)
          (herald--hide-control-frame frame)
        (delete-window board-window)))))

(defun herald--fit-control-frame (frame parent)
  "Position and size control child FRAME across the top of PARENT."
  (when (and (frame-live-p frame) (frame-live-p parent))
    (let* ((edges (window-pixel-edges (frame-root-window parent)))
           (left (nth 0 edges))
           (top (nth 1 edges))
           (parent-width (- (nth 2 edges) left))
           (parent-height (- (nth 3 edges) top))
           (board-window (frame-root-window frame))
           (extra-width (max 0 (- (frame-pixel-width frame)
                                  (frame-text-width frame))))
           (text-width (max 1 (- parent-width extra-width)))
           (line-height (max 1 (window-default-line-height board-window)))
           (chrome (+ (window-header-line-height board-window)
                      (window-mode-line-height board-window)))
           (min-height (max (* window-min-height line-height)
                            (+ line-height chrome)))
           (max-height (max min-height (/ parent-height 3)))
           (content-height (cdr (window-text-pixel-size
                                 board-window nil t nil max-height t)))
           (text-height (max min-height (min max-height content-height)))
           (pos (frame-position frame))
           (frame-resize-pixelwise t))
      (unless (and (= left (car pos))
                   (= top (cdr pos))
                   (= text-width (frame-text-width frame))
                   (= text-height (frame-text-height frame)))
        (modify-frame-parameters
         frame `((left . ,left)
                 (top . ,top)
                 (width . (text-pixels . ,text-width))
                 (height . (text-pixels . ,text-height))))))))

(defun herald--control-frame-appearance (parent)
  "Return appearance frame parameters matching PARENT for a child frame."
  (let ((bg (frame-parameter parent 'background-color))
        (fg (frame-parameter parent 'foreground-color)))
    `(,@(when (and (stringp bg) (not (string-prefix-p "unspecified" bg)))
          `((background-color . ,bg)))
      ,@(when (and (stringp fg) (not (string-prefix-p "unspecified" fg)))
          `((foreground-color . ,fg)))
      (font . ,(frame-parameter parent 'font))
      (left-fringe . ,(frame-parameter parent 'left-fringe))
      (right-fringe . ,(frame-parameter parent 'right-fringe)))))

(defun herald--sync-control-frame-appearance (frame parent)
  "Update FRAME's colors, font and fringes if PARENT's have changed."
  (let ((changes nil)
        (frame-inhibit-implied-resize t))
    (pcase-dolist (`(,param . ,val) (herald--control-frame-appearance parent))
      (unless (equal (frame-parameter frame param) val)
        (push (cons param val) changes)))
    (when changes
      (modify-frame-parameters frame (nreverse changes)))))

(defun herald--open-control-frame (parent board)
  "Return a hidden child frame on PARENT displaying BOARD, reusing one if cached."
  (let* ((inhibit-redisplay t)
         (frame-inhibit-implied-resize t)
         (frame-resize-pixelwise t)
         (before-make-frame-hook nil)
         (after-make-frame-functions nil)
         (redirect (herald--control-redirect-focus-p parent))
         (cached (herald--control-cached-frame parent))
         (child
          (if (and cached
                   (window-live-p (frame-root-window cached))
                   (eq (not (null (frame-parameter cached 'no-accept-focus)))
                       redirect))
              (progn
                (herald--sync-control-frame-appearance cached parent)
                cached)
            (when cached
              (herald--delete-control-frame cached))
            (let* ((root (frame-root-window parent))
                   (edges (window-pixel-edges root))
                   (fringes (window-fringes root))
                   (left (nth 0 edges))
                   (top (nth 1 edges))
                   (width (max 1 (- (nth 2 edges) left 2
                                    (or (nth 0 fringes) 0)
                                    (or (nth 1 fringes) 0))))
                   (rows (max window-min-height
                              (min (max window-min-height (/ (frame-height parent) 3))
                                   (+ 2 (with-current-buffer board
                                          (count-lines (point-min) (point-max))))))))
              (make-frame
               `((parent-frame . ,parent)
                 (herald-control-frame . t)
                 (minibuffer . ,(minibuffer-window parent))
                 (visibility . nil)
                 (undecorated . t)
                 (fullscreen . nil)
                 (no-accept-focus . ,redirect)
                 ,@(when redirect '((no-focus-on-map . t)))
                 (no-other-frame . t)
                 (skip-taskbar . t)
                 (desktop-dont-save . t)
                 (menu-bar-lines . 0)
                 (tool-bar-lines . 0)
                 (tab-bar-lines . 0)
                 (vertical-scroll-bars . nil)
                 (horizontal-scroll-bars . nil)
                 (border-width . 0)
                 (child-frame-border-width . 1)
                 (unsplittable . t)
                 (z-group . above)
                 ,@(herald--control-frame-appearance parent)
                 (left . ,left)
                 (top . ,top)
                 (width . (text-pixels . ,width))
                 (height . ,rows)))))))
    (unless (eq (window-buffer (frame-root-window child)) board)
      (set-window-buffer (frame-root-window child) board))
    child))

(defun herald--sync-control-focus (&optional _frame)
  "Keep parent-to-child focus redirection in step with the selected frame.
Used on PGTK where the control child frame has `no-accept-focus' set."
  (let* ((selected (selected-frame))
         (parent (herald--control-parent-frame selected))
         (child (herald--control-child-frame parent)))
    (when (and child
               (herald--control-redirected-frame-p child)
               (frame-live-p parent))
      (cond
       ((eq selected child)
        (unless (eq (frame-focus parent) child)
          (redirect-frame-focus parent child)))
       ((and (eq selected parent)
             (not (active-minibuffer-window))
             (memq (frame-focus parent) (list child parent)))
        (redirect-frame-focus parent nil))))))

(defun herald--sync-control-frame (frame)
  "Keep FRAME's control child frame aligned when FRAME resizes."
  (when (and (frame-live-p frame)
             (not (herald--control-frame-p frame)))
    (when-let* ((child (herald--control-child-frame frame))
                (board-window (frame-root-window child))
                (target (window-parameter board-window 'herald-control)))
      (if (window-live-p target)
          (progn
            (herald--attach-control-other-window frame)
            (herald--fit-control-frame child frame))
        (herald--hide-control-frame child)))))

;;;###autoload
(defun herald-control ()
  "Fill the frame with the agent board above the current buffer.
In the board, RET shows the agent on the current line in the window
below and selects it, and o or C-o shows it there without leaving the
board.  The window below keeps its current buffer until you choose
something from the board; if it is already an agent, point starts on
that agent's line.

On graphical frames, when `herald-control-child-frame' is non-nil,
the board opens in a child frame at the top of the frame so the
window below is not resized.

Called again, leave the control screen with `herald-control-quit'."
  (interactive)
  (if (herald--control-board-window)
      (herald-control-quit)
    (when (window-parameter nil 'herald-popup)
      (quit-window))
    (let ((agent (herald--buffer-agent))
          (single-window (= (length (window-list nil 'no-minibuf)) 1))
          (origin-buffer (window-buffer))
          (configuration (current-window-configuration))
          (board (herald--board)))
      ;; Side windows included; `herald-control-quit' brings them back.
      (unless single-window
        (let ((ignore-window-parameters t))
          (delete-other-windows)))
      ;; This window may have been the board's popup or dedicated.
      (set-window-parameter nil 'herald-popup nil)
      (set-window-dedicated-p nil nil)
      (let* ((agent-window (selected-window))
             (parent (window-frame agent-window))
             (child (when (herald--control-use-child-frame-p parent)
                      (herald--open-control-frame parent board)))
             (board-window (if child
                               (frame-root-window child)
                             (let ((win (split-window agent-window nil 'above)))
                               (set-window-buffer win board)
                               win))))
        ;; Avoid showing the board in both windows if called from *herald*.
        (when (eq (window-buffer agent-window) board)
          (set-window-buffer agent-window (other-buffer board t)))
        (set-window-parameter board-window 'herald-control agent-window)
        (set-window-parameter board-window 'herald-control-configuration
                              (if (and child single-window)
                                  (cons origin-buffer configuration)
                                configuration))
        (with-current-buffer board
          (goto-char (point-min))
          (when agent
            (when-let* ((line (car (herald--agent-lines
                                    (lambda (other) (eq other agent))))))
              (goto-char line)))
          (set-window-point board-window (point))
          (when hl-line-mode
            (hl-line-highlight)))
        (if child
            (progn
              (let ((inhibit-redisplay t)
                    (frame-inhibit-implied-resize t))
                (set-frame-parameter child 'herald-control-active t)
                (set-window-parameter board-window 'other-window
                                      #'herald--control-other-window)
                (herald--attach-control-other-window parent)
                (herald--fit-control-frame child parent))
              (make-frame-visible child)
              (herald--select-window board-window))
          (select-window board-window)
          (herald--fit-board board-window 3))))))

(defun herald-control-quit ()
  "Leave the control screen, putting back the windows it replaced.
From the window below the board, keep what it shows: select it where
those windows already show it, or else show it in the window that was
selected."
  (interactive)
  (when-let* ((board (herald--control-board-window)))
    (let* ((keep (unless (eq board (selected-window))
                   (window-buffer)))
           (saved (window-parameter board 'herald-control-configuration))
           (board-frame (window-frame board))
           (child-frame (and (herald--control-frame-p board-frame)
                             board-frame)))
      (when child-frame
        (herald--hide-control-frame child-frame))
      (if (and (consp saved) (= (length (window-list nil 'no-minibuf)) 1))
          (unless keep
            (let ((origin (car saved)))
              (when (and (buffer-live-p origin)
                         (not (eq (window-buffer) origin)))
                (switch-to-buffer origin nil t))))
        (set-window-configuration (if (consp saved) (cdr saved) saved))
        (when keep
          (if-let* ((window (get-buffer-window keep)))
              (select-window window)
            (switch-to-buffer keep nil t)))))))

;;;###autoload
(defun herald-next ()
  "Switch to the agent that has waited longest for attention.
Blocked agents come before agents that have finished."
  (interactive)
  (if-let* ((agent (seq-find (lambda (agent)
                               (and (herald--needs-attention-p agent)
                                    (not (eq (herald-agent-buffer agent)
                                             (current-buffer)))))
                             (herald--sorted-agents))))
      (herald--show-agent (herald-agent-buffer agent))
    (message "No agents need attention")))

;;; Agent integrations and launching via Rex

(defun herald--read-json-file (file)
  "Return the JSON object in FILE as an alist, or nil if it can't be read.
Only a readable regular file of up to 1 MiB is read: a project's settings
come from its repository, which could make one a pipe, a device or a
huge file to hang Emacs."
  (when (herald--safe-file-p file (* 1024 1024))
    (ignore-errors
      (with-temp-buffer
        (insert-file-contents file)
        (json-parse-buffer :object-type 'alist
                           :null-object :null :false-object :false)))))

(defun herald--safe-file-p (file &optional max-size)
  "Return non-nil if FILE is a readable regular file, of at most MAX-SIZE bytes.
Reading a pipe or a device such as /dev/zero would never finish."
  (and (file-regular-p file)
       (file-readable-p file)
       (or (not max-size)
           (when-let* ((attrs (file-attributes (file-truename file))))
             (<= (file-attribute-size attrs) max-size)))))

(defun herald--statusline-setting (statusline &optional extra)
  "Return STATUSLINE, a statusLine setting, wrapped in bin/herald-statusline.
The command becomes bin/herald-statusline, given STATUSLINE's own
command, if any, to run.  STATUSLINE's other keys, such as padding,
are kept.  Without a command of its own, EXTRA, an alist, is added."
  (let* ((command (alist-get 'command statusline))
         (own (and (stringp command) (not (string-empty-p command))))
         (extra (unless own extra))
         (wrapper (shell-quote-argument
                   (expand-file-name "bin/herald-statusline" herald--root))))
    `((type . "command")
      ,@(seq-remove (lambda (entry)
                      (memq (car entry) `(type command ,@(mapcar #'car extra))))
                    statusline)
      ,@extra
      (command . ,(if own
                      (concat wrapper " " (shell-quote-argument command))
                    wrapper)))))

(defun herald--statusline-settings (files &optional extra)
  "Return --settings JSON wrapping the first statusLine found in FILES.
EXTRA is passed to `herald--statusline-setting'."
  (let ((statusline
         (seq-some (lambda (file)
                     (let ((s (alist-get 'statusLine (herald--read-json-file file))))
                       (and (consp s) s)))
                   files)))
    (json-serialize
     `((statusLine . ,(herald--statusline-setting statusline extra)))
     :null-object :null :false-object :false)))

(defun herald--claude-settings (directory)
  "Return the --settings JSON that wraps the status line in DIRECTORY.
Looks in the project's local and shared settings, then the user's."
  (let ((config (or (getenv "CLAUDE_CONFIG_DIR") "~/.claude")))
    (herald--statusline-settings
     (list (expand-file-name ".claude/settings.local.json" directory)
           (expand-file-name ".claude/settings.json" directory)
           (expand-file-name "settings.json" config)))))

(defconst herald--codex-hooks
  '(("SessionStart") ("UserPromptSubmit") ("PermissionRequest")
    ("PostToolUse") ("PostModelRequest" . "async=true") ("Stop")
    ;; Codex waits at most 1 second for these unless told otherwise.
    ("Interrupt" . "timeout=3") ("SessionEnd" . "timeout=3"))
  "Codex hook events that report to herald, each with extra handler settings.
PostModelRequest only brings the context use, so it need not hold up
the agent.")

(defun herald--toml-string (string)
  "Return STRING as a TOML basic string."
  ;; JSON's string escapes are all valid in TOML.
  (substring (json-serialize (vector string)) 1 -1))

(defun herald--codex-args ()
  "Return the arguments that give Codex bin/herald-hook as its hooks.
The hooks go in as -c config overrides, for this session only.  Codex
runs them only once you have trusted them, which it asks about when
it starts and then remembers.  --no-daemon keeps the session out of Codex's
shared background server: one started in another block would run
the hooks with that block's REX_BLOCK instead of this one's."
  (let ((command (herald--toml-string
                  (concat (shell-quote-argument
                           (expand-file-name "bin/herald-hook" herald--root))
                          " codex"))))
    (cons "--no-daemon"
          (mapcan (lambda (hook)
                    (list "-c"
                          (format "hooks.%s=[{hooks=[{type=\"command\",command=%s%s}]}]"
                                  (car hook) command
                                  (if (cdr hook) (concat "," (cdr hook)) ""))))
                  herald--codex-hooks))))

(defun herald--integration-args (program &optional directory)
  "Return arguments that load herald's integration into PROGRAM.
PROGRAM is matched by its file name: claude, codex, pi, or agy for the
Antigravity CLI.  DIRECTORY is where it will run, used to find Claude
Code's project settings.  Returns nil for other programs, or when the
integration files are missing."
  (pcase (file-name-nondirectory program)
    ("claude"
     (when (file-exists-p (expand-file-name ".claude-plugin/plugin.json" herald--root))
       (append (list "--plugin-dir" (directory-file-name herald--root))
               (and herald-claude-statusline
                    (list "--settings"
                          (herald--claude-settings
                           (or directory default-directory)))))))
    ("codex" (herald--codex-args))
    ("pi"
     (let ((extension (expand-file-name "pi/herald.ts" herald--root)))
       (when (file-exists-p extension)
         (list "-e" extension))))
    ((or "agy" "antigravity")
     (list "--settings"
           (herald--statusline-settings
            (list (expand-file-name "~/.gemini/antigravity-cli/settings.json"))
            '((stack_with_default . t)))))))

(defvar herald--agent-history nil
  "Minibuffer history of agent names for `herald-launch'.")

(defun herald--read-agent ()
  "Read the name of an agent in `herald-agent-commands'."
  (let ((default (or (car herald--agent-history)
                     (caar herald-agent-commands))))
    (completing-read (format-prompt "Agent" default)
                     herald-agent-commands nil t nil
                     'herald--agent-history default)))

(defun herald--launch-agent ()
  "Return the agent name for an interactive `herald-launch'.
Uses `herald-default-agent' when non-nil, otherwise prompts with
`herald--read-agent'."
  (if herald-default-agent
      (if (assoc herald-default-agent herald-agent-commands)
          herald-default-agent
        (user-error "Unknown agent: %s" herald-default-agent))
    (herald--read-agent)))

(defun herald--launch-directory (&optional choose)
  "Return the directory to launch an agent in.
That is the current project's root, unless CHOOSE is non-nil or there
is no current project, in which case ask for a project."
  (or (and (not choose)
           (when-let* ((project (project-current)))
             (project-root project)))
      (project-prompt-project-dir)))

(defun herald-project-session-label (directory)
  "Return the Rex session label for DIRECTORY, matching `rexel-project'."
  (file-name-nondirectory (directory-file-name directory)))

(defun herald--tab-label (agent name)
  "Return the Rex tab label for AGENT with optional NAME."
  (let ((name (and name (string-trim name))))
    (if (and name (not (string-empty-p name)))
        (format "%s (%s)" agent name)
      agent)))

(defun herald--shell-env ()
  "Return `rexel-environment' as an alist for Rex's terminal shell options."
  (when (bound-and-true-p rexel-environment)
    (mapcar (lambda (entry)
              (let ((end (string-search "=" entry)))
                (if end
                    (cons (intern (substring entry 0 end))
                          (substring entry (1+ end)))
                  (cons (intern entry) :null))))
            rexel-environment)))

(defun herald--block-layout (argv cwd)
  "Return a Rex layout holding one terminal block running ARGV in CWD."
  (let* ((env (herald--shell-env))
         (options `(,@(when cwd `((cwd . ,cwd)))
                    (command . ,(vconcat argv))
                    ,@(when herald-interactive-shell `((interactive . t)))
                    ,@(when env `((env . ,env))))))
    `((block . ((flavor . "com.superlogical.terminal.shell")
                (options . ,options))))))

(defun herald--launch-host (directory)
  "Return the Rex host label to use for DIRECTORY."
  (if-let* ((remote (file-remote-p directory))
            (host (file-remote-p directory 'host))
            (name (replace-regexp-in-string "#.*\\'" "" host)))
      (or (seq-find (lambda (label)
                      (and (stringp label) (string-equal-ignore-case label name)))
                    (append (and (fboundp 'rexel-connected-hosts)
                                 (rexel-connected-hosts))
                            (and (fboundp 'rexel-known-hosts)
                                 (rexel-known-hosts))))
          herald-host)
    herald-host))

(defun herald--server-cwd (directory host)
  "Return DIRECTORY as a path on HOST's Rex server, or nil."
  (cond ((file-remote-p directory)
         (directory-file-name (file-local-name directory)))
        ((null host)
         (directory-file-name (expand-file-name directory)))
        (t nil)))

(defun herald--ensure-connected (host callback)
  "Ensure rexel has an open connection to HOST, then call CALLBACK."
  (if (and (fboundp 'rexel-connected-hosts)
           (member host (rexel-connected-hosts)))
      (funcall callback)
    (when (and (null host)
               (fboundp 'rexel-known-hosts)
               (not (member nil (rexel-known-hosts)))
               (fboundp 'rexel-start-server)
               (let ((auto (if (boundp 'rexel-autostart-server)
                               rexel-autostart-server
                             t)))
                 (or (eq auto t)
                     (and (eq auto 'ask)
                          (y-or-n-p "No Rex server is running.  Start one? ")))))
      (rexel-start-server))
    (rexel-connect host callback)))

(defun herald--launch-display-action (target-window)
  "Return a `display-buffer' action preferring TARGET-WINDOW if still live."
  (if (window-live-p target-window)
      (cons (cons (lambda (buffer _alist)
                    (when (window-live-p target-window)
                      (set-window-buffer target-window buffer)
                      target-window))
                  (ensure-list (car herald--agent-display-action)))
            (cdr herald--agent-display-action))
    herald--agent-display-action))

(defun herald--apply-pending-launch (&optional buffer)
  "Apply pending launch metadata to BUFFER if its Rex block was launched by us."
  (let* ((buffer (or buffer (current-buffer)))
         (bid (and (buffer-live-p buffer) (herald--block-id buffer)))
         (pending (and bid (gethash bid herald--pending-launches))))
    (when pending
      (remhash bid herald--pending-launches)
      (let ((name (alist-get 'buffer-name pending))
            (dir (alist-get 'launch-directory pending))
            (events (nreverse (alist-get 'events pending))))
        (with-current-buffer buffer
          (setq herald--launch-directory dir)
          (when dir
            (setq default-directory dir))
          (setq-local ghostel-buffer-name-function nil)
          (setq-local ghostel-annotation-function #'herald--annotation)
          (when name
            (rename-buffer name t)))
        (dolist (event events)
          (herald--report-event bid event))))))

(defun herald--on-block-open ()
  "Configure a Rex block buffer for herald when `rexel-block-mode' runs."
  (herald--apply-pending-launch (current-buffer))
  (when-let* ((bid (herald--block-id))
              (agent (gethash bid herald--agents)))
    (setf (herald-agent-buffer agent) (current-buffer))
    (setq-local ghostel-annotation-function #'herald--annotation)
    (herald--refresh)))

;;;###autoload
(defun herald-launch (agent directory &optional name)
  "Start AGENT in a new Rex terminal block in DIRECTORY via rexel.
AGENT is a name in `herald-agent-commands'.  The buffer is named
\"*AGENT: PROJECT*\", or \"*AGENT: PROJECT (NAME)*\" when NAME is a
non-empty string, and keeps that name.  The block opens in the Rex
session named by `herald-session-function' (by default the project's
session, creating it if needed).
Interactively, use `herald-default-agent' when non-nil, otherwise
prompt for an agent.  DIRECTORY is the current project's root; with one
prefix argument, or outside a project, choose a project.  Ask for NAME
when `herald-launch-ask-name' is non-nil, or with two prefix arguments,
which also keep the current project."
  (interactive (list (herald--launch-agent)
                     (herald--launch-directory (equal current-prefix-arg '(4)))
                     (and (or herald-launch-ask-name
                              (equal current-prefix-arg '(16)))
                          (read-string "Name (optional): "))))
  (unless (fboundp 'rexel-request)
    (require 'rexel))
  (let* ((command (or (cdr (assoc agent herald-agent-commands))
                      (user-error "Unknown agent: %s" agent)))
         (directory (file-name-as-directory (expand-file-name directory)))
         (project (file-name-nondirectory (directory-file-name directory)))
         (buffer-name (herald--agent-buffer-name
                       (format "%s: %s" agent project) name))
         (tab-label (herald--tab-label agent name))
         (session-label (and herald-session-function
                             (funcall herald-session-function directory)))
         (session-label (and (stringp session-label)
                             (not (string-empty-p session-label))
                             session-label))
         (argv (cons (car command)
                     (append (and herald-load-integrations
                                  (herald--integration-args (car command) directory))
                             (cdr command))))
         (host (herald--launch-host directory))
         (cwd (herald--server-cwd directory host))
         (layout (herald--block-layout argv cwd))
         (_left (herald--leave-board))
         (target-window (selected-window))
         (display-action (herald--launch-display-action target-window)))
    (cl-labels
        ((show (sid bid)
           (if (not (and sid bid))
               (message "herald: Rex server returned no block for %s" agent)
             (puthash bid `((buffer-name . ,buffer-name)
                            (launch-directory . ,directory)
                            (events . nil))
                      herald--pending-launches)
             (rexel-show-block host sid bid display-action)
             (when-let* ((buf (and (fboundp 'rexel-block-buffer)
                                   (rexel-block-buffer bid))))
               (herald--apply-pending-launch buf))))
         (create-session ()
           (rexel-request
            host "session.create"
            `(,@(when session-label `((label . ,session-label)))
              (initial_windows
               . ,(vector `((window_label . ,tab-label)
                            (layout . ,layout)))))
            (lambda (result err)
              (if err
                  (message "herald: session.create: %s"
                           (or (alist-get 'message err) err))
                (let ((win (seq-first (alist-get 'initial_windows result))))
                  (show (alist-get 'session_id result)
                        (seq-first (alist-get 'block_ids win))))))))
         (create-tab (sid)
           (rexel-request
            host "session.new_window"
            `((session_id . ,sid)
              (window_label . ,tab-label)
              (focus . t)
              (layout . ,layout))
            (lambda (result err)
              (if err
                  (message "herald: session.new_window: %s"
                           (or (alist-get 'message err) err))
                (show sid (seq-first (alist-get 'block_ids result))))))))
      (herald--ensure-connected
       host
       (lambda ()
         (if (not session-label)
             (create-session)
           (rexel-request
            host "session.list" nil
            (lambda (result err)
              (if err
                  (message "herald: session.list: %s"
                           (or (alist-get 'message err) err))
                (if-let* ((existing
                           (seq-find (lambda (s)
                                       (equal (alist-get 'label s) session-label))
                                     (alist-get 'sessions result))))
                    (create-tab (alist-get 'session_id existing))
                  (create-session)))))))))
    nil))

(defun herald--forget-current-buffer ()
  "Stop tracking the agent in the buffer being killed."
  (when-let* ((id (herald--block-id)))
    (remhash id herald--pending-launches)
    (when (gethash id herald--agents)
      (remhash id herald--agents)
      (herald--refresh))))

(defun herald--mark-seen (&rest _)
  "Mark a finished agent idle once its buffer is selected.
Also redraws the board buffer if it was switched to while stale."
  (let ((buf (window-buffer (selected-window))))
    (when (and herald--board-stale
               (eq buf (get-buffer herald-buffer-name)))
      (herald--redraw-board buf))
    (when-let* ((agent (herald--buffer-agent buf))
                ((eq (herald-agent-status agent) 'done)))
      (herald--set-status agent 'idle)
      (herald--refresh))))

(defun herald--read-agent-buffer (prompt)
  "Read the name of an agent buffer with PROMPT and return the buffer.
Candidates are ordered by need for attention, and annotated with the
agent's status, terminal title and directory.  The default is the first
one that is not the current buffer."
  (let* ((agents (or (herald--sorted-agents) (user-error "No agents")))
         (table (mapcar (lambda (agent)
                          (cons (buffer-name (herald-agent-buffer agent)) agent))
                        agents))
         (width (apply #'max (mapcar (lambda (entry) (string-width (car entry)))
                                     table)))
         (annotate
          (lambda (name)
            (when-let* ((agent (cdr (assoc name table))))
              (concat (make-string (- (1+ width) (string-width name)) ?\s)
                      (string-pad (herald--status-label agent) 8)
                      (truncate-string-to-width (herald--agent-summary agent) 40
                                                nil ?\s t)
                      "  "
                      (herald--agent-cwd-label agent)))))
         (collection
          (lambda (string pred action)
            (if (eq action 'metadata)
                `(metadata (category . buffer)
                           (annotation-function . ,annotate)
                           (display-sort-function . identity)
                           (cycle-sort-function . identity))
              (complete-with-action action table string pred))))
         (default (car (or (seq-find (lambda (entry)
                                       (not (eq (herald-agent-buffer (cdr entry))
                                                (current-buffer))))
                                     table)
                           (car table))))
         (name (completing-read (format-prompt prompt default)
                                collection nil t nil nil default)))
    (herald-agent-buffer (cdr (assoc name table)))))

;;;###autoload
(defun herald-switch-to-agent (buffer)
  "Switch to the agent BUFFER.
Interactively, choose from the tracked agents, the ones most in need of
attention first."
  (interactive (list (herald--read-agent-buffer "Agent")))
  (herald--show-agent buffer herald--agent-display-action))

;;; Transcripts

(defcustom herald-transcript-major-mode
  (if (fboundp 'markdown-mode) 'markdown-mode 'text-mode)
  "Major mode for transcript buffers, which hold Markdown."
  :type 'function)

(defvar-local herald--transcript-source nil
  "The agent buffer whose conversation this transcript buffer shows.")

(defvar-keymap herald-transcript-mode-map
  "q" #'herald-transcript-toggle
  "g" #'herald-transcript-refresh)

(define-minor-mode herald-transcript-mode
  "Minor mode for an agent's transcript buffer.
\\<herald-transcript-mode-map>\\[herald-transcript-toggle] goes back to \
the agent and \\[herald-transcript-refresh] rereads the conversation."
  :lighter " Transcript")

(defconst herald--tool-input-keys
  '(command file_path path pattern url query description prompt skill
            CommandLine AbsolutePath TargetFile Path DirectoryPath SearchPath
            Query Url Pattern toolSummary paths)
  "Tool inputs that best describe a tool call, most telling first.")

(defun herald--read-json-lines (file &optional regexp)
  "Return the JSON objects on the lines of FILE, as alists, in order.
When REGEXP is non-nil, only parse lines it matches.  Lines that don't
parse are skipped, so a line still being written is too."
  (with-temp-buffer
    (insert-file-contents file)
    (goto-char (point-min))
    (let ((objects nil))
      (while (if regexp
                 (re-search-forward regexp nil t)
               (not (eobp)))
        (beginning-of-line)
        (let ((end (line-end-position)))
          (when-let* ((object (ignore-errors
                                (json-parse-buffer :object-type 'alist
                                                   :array-type 'list
                                                   :null-object nil
                                                   :false-object nil))))
            (push object objects))
          (goto-char end)
          (forward-line 1)))
      (nreverse objects))))

(defun herald--transcript-prompt (content)
  "Return what the user wrote in message CONTENT, or nil if nothing.
CONTENT is a string or a list of content blocks.  Tool results, and
the markup Claude Code records for slash commands, give nil."
  (let ((text (string-trim
               (if (stringp content)
                   content
                 (mapconcat (lambda (block)
                              (if (equal (alist-get 'type block) "text")
                                  (or (alist-get 'text block) "")
                                ""))
                            content "\n\n")))))
    (unless (or (string-empty-p text)
                (string-match-p "\\`<\\(?:command-\\|local-command-\\)" text))
      text)))

(defun herald--claude-transcript (file)
  "Return the conversation in Claude Code transcript FILE as items.
See `herald--insert-transcript' for the items."
  (let ((items nil))
    (dolist (entry (herald--read-json-lines
                    file "\"type\":\"\\(?:user\\|assistant\\)\""))
      (let ((content (alist-get 'content (alist-get 'message entry))))
        (unless (or (alist-get 'isSidechain entry)
                    (alist-get 'isMeta entry)
                    (alist-get 'isCompactSummary entry))
          (pcase (alist-get 'type entry)
            ("user"
             (when-let* ((prompt (herald--transcript-prompt content)))
               (push (if (string-prefix-p "[Request interrupted" prompt)
                         '(note "Interrupted")
                       (list 'prompt prompt))
                     items)))
            ("assistant"
             (dolist (block (and (listp content) content))
               (pcase (alist-get 'type block)
                 ("text" (push (list 'text (alist-get 'text block)) items))
                 ("tool_use" (push (list 'tool (alist-get 'name block)
                                         (alist-get 'input block))
                                   items)))))))))
    (nreverse items)))

(defun herald--error-note (text)
  "Return the transcript note for an error, with message TEXT if a string."
  (list 'note (if (stringp text) (concat "Error: " text) "Error")))

(defun herald--pi-branch (entries)
  "Return the entries on the current branch of Pi session ENTRIES.
Pi keeps every branch of a session in one file, linked by parentId,
and the last entry is where you are.  Walk back from it to the root."
  (let ((by-id (make-hash-table :test #'equal))
        (leaf nil))
    (dolist (entry entries)
      (when-let* ((id (alist-get 'id entry))
                  ((not (equal (alist-get 'type entry) "session"))))
        (puthash id entry by-id)
        (setq leaf entry)))
    (let ((branch nil)
          (seen (make-hash-table :test #'equal)))
      (while (and leaf (not (gethash (alist-get 'id leaf) seen)))
        (puthash (alist-get 'id leaf) t seen)
        (push leaf branch)
        (setq leaf (gethash (alist-get 'parentId leaf) by-id)))
      branch)))

(defun herald--pi-transcript (file)
  "Return the conversation in Pi session FILE as items.
See `herald--insert-transcript' for the items."
  (let ((items nil))
    (dolist (entry (herald--pi-branch (herald--read-json-lines file)))
      (when (equal (alist-get 'type entry) "message")
        (let* ((message (alist-get 'message entry))
               (content (alist-get 'content message)))
          (pcase (alist-get 'role message)
            ("user"
             (when-let* ((prompt (herald--transcript-prompt content)))
               (push (list 'prompt prompt) items)))
            ("assistant"
             (dolist (block (and (listp content) content))
               (pcase (alist-get 'type block)
                 ("text" (push (list 'text (alist-get 'text block)) items))
                 ("toolCall" (push (list 'tool (alist-get 'name block)
                                         (alist-get 'arguments block))
                                   items))))
             (pcase (alist-get 'stopReason message)
               ("aborted" (push '(note "Interrupted") items))
               ("error" (push (herald--error-note (alist-get 'errorMessage message))
                              items))))))))
    (nreverse items)))

(defun herald--agy-argument (value)
  "Return Antigravity tool argument VALUE decoded.
The transcript holds each argument as JSON in a string, such as
\"\\\"make test\\\"\", so decode the string when it parses."
  (or (and (stringp value)
           (ignore-errors (json-parse-string value :null-object nil
                                             :false-object nil)))
      value))

(defun herald--agy-prompt (content)
  "Return what the user wrote in Antigravity user input CONTENT, or nil.
The CLI wraps it in <USER_REQUEST> and adds metadata after it."
  (when (stringp content)
    (let* ((open "<USER_REQUEST>")
           (start (string-search open content))
           (end (and start (string-search "</USER_REQUEST>" content start))))
      (herald--transcript-prompt
       (if end
           (substring content (+ start (length open)) end)
         content)))))

(defun herald--agy-transcript (file)
  "Return the conversation in Antigravity CLI transcript FILE as items.
See `herald--insert-transcript' for the items.  Each line is a step;
tool output and other steps are left out."
  (let ((items nil))
    (dolist (step (herald--read-json-lines
                   file "\"type\":\"\\(?:USER_INPUT\\|PLANNER_RESPONSE\\)\""))
      (pcase (alist-get 'type step)
        ("USER_INPUT"
         (when-let* ((prompt (herald--agy-prompt (alist-get 'content step))))
           (push (list 'prompt prompt) items)))
        ("PLANNER_RESPONSE"
         (let ((text (alist-get 'content step)))
           (when (stringp text)
             (push (list 'text text) items)))
         (dolist (call (alist-get 'tool_calls step))
           (push (list 'tool (alist-get 'name call)
                       (mapcar (lambda (arg)
                                 (cons (car arg) (herald--agy-argument (cdr arg))))
                               (alist-get 'args call)))
                 items))))
      (when (member (alist-get 'status step) '("CANCELED" "CANCELLED"))
        (push '(note "Interrupted") items)))
    (nreverse items)))

(defun herald--codex-command (command)
  "Return Codex COMMAND, a string or a list of arguments, as one string.
Codex runs commands through a shell, as (\"/bin/zsh\" \"-lc\" SCRIPT),
so that gives SCRIPT."
  (cond ((stringp command) command)
        ((and (= (length command) 3)
              (member (nth 1 command) '("-c" "-lc")))
         (nth 2 command))
        (t (combine-and-quote-strings (seq-filter #'stringp command)))))

(defun herald--codex-item (item)
  "Return the transcript item for Codex thread ITEM, or nil to leave it out.
See `herald--insert-transcript' for the items."
  (pcase (alist-get 'type item)
    ("UserMessage"
     (when-let* ((prompt (herald--transcript-prompt (alist-get 'content item))))
       (list 'prompt prompt)))
    ("AgentMessage"
     (list 'text (mapconcat (lambda (block)
                              (if (member (alist-get 'type block) '("Text" "text"))
                                  (or (alist-get 'text block) "")
                                ""))
                            (alist-get 'content item) "\n\n")))
    ("CommandExecution"
     (list 'tool "Shell"
           `((command . ,(herald--codex-command (alist-get 'command item))))))
    ("FileChange"
     (list 'tool "Edit"
           `((paths . ,(mapconcat (lambda (change)
                                    (abbreviate-file-name (symbol-name (car change))))
                                  (alist-get 'changes item) ", ")))))
    ("McpToolCall"
     (list 'tool (or (alist-get 'tool item) "MCP") (alist-get 'arguments item)))
    ("WebSearch" (list 'tool "WebSearch" item))))

(defun herald--codex-transcript (file)
  "Return the conversation in Codex rollout FILE as items.
See `herald--insert-transcript' for the items.  Codex records each
finished prompt, reply and tool call as an item_completed event;
tool output, reasoning and the model's raw input are left out."
  (let ((items nil))
    (dolist (line (herald--read-json-lines
                   file "\"type\":\"\\(?:item_completed\\|turn_aborted\\|error\\)\""))
      (let ((event (alist-get 'payload line)))
        (when (equal (alist-get 'type line) "event_msg")
          (pcase (alist-get 'type event)
            ("item_completed"
             (when-let* ((item (herald--codex-item (alist-get 'item event))))
               (push item items)))
            ("turn_aborted" (push '(note "Interrupted") items))
            ("error" (push (herald--error-note (alist-get 'message event)) items))))))
    (nreverse items)))

(defun herald--transcript-kind (file)
  "Return which agent wrote transcript FILE: claude, codex, pi or agy.
Pi sessions start with a header, Codex rollouts with session metadata
and Antigravity steps with an index."
  (with-temp-buffer
    (insert-file-contents file nil 0 200)
    (cond ((looking-at-p "{\"type\":\"session\"") 'pi)
          ((looking-at-p "{\"step_index\"") 'agy)
          ((re-search-forward "\\`{[^{]*\"type\":\"session_meta\"" nil t) 'codex)
          (t 'claude))))

(defun herald--transcript (file)
  "Return (AGENT . ITEMS): who replies in transcript FILE, and what was said."
  (pcase (herald--transcript-kind file)
    ('pi (cons "Pi" (herald--pi-transcript file)))
    ('agy (cons "Antigravity" (herald--agy-transcript file)))
    ('codex (cons "Codex" (herald--codex-transcript file)))
    (_ (cons "Claude" (herald--claude-transcript file)))))

(defun herald--tool-summary (name input)
  "Return a one-line summary of a call to tool NAME with INPUT, an alist."
  (let* ((detail (and (consp input)
                      (seq-some (lambda (key)
                                  (let ((value (alist-get key input)))
                                    (and (stringp value)
                                         (not (string-empty-p value))
                                         value)))
                                herald--tool-input-keys)))
         (first-line (and detail
                          (if-let* ((nl (string-search "\n" detail)))
                              (substring detail 0 nl)
                            detail)))
         (summary (concat name
                          (and first-line
                               (concat ": " (truncate-string-to-width
                                             first-line 100 nil nil t))))))
    (if (string-search "`" summary)
        (format "`` %s ``" summary)
      (format "`%s`" summary))))

(defun herald--insert-transcript (agent items)
  "Insert a conversation with AGENT as Markdown at point.
ITEMS are, in order, (prompt TEXT) for what you wrote, (text TEXT) and
\(tool NAME INPUT) for the agent's replies and tool calls, and (note
TEXT) for things such as an interruption.  Each prompt is a level-one
heading, so outline commands move between turns.  Replies are under a
level-two heading naming AGENT, with each tool call as a one-line list
item."
  (let ((last nil))                     ; nil, text or tool
    (cl-flet ((put (kind &rest strings)
                (when (and (eq last 'tool) (not (eq kind 'tool)))
                  (insert "\n"))
                (apply #'insert strings)
                (setq last kind))
              (reply ()
                (unless last
                  (insert "## " agent "\n\n"))))
      (dolist (item items)
        (pcase item
          (`(prompt ,text)
           (put nil "# You\n\n" text "\n\n"))
          (`(text ,text)
           (let ((text (string-trim (or text ""))))
             (unless (string-empty-p text)
               (reply)
               (put 'text text "\n\n"))))
          (`(tool ,name ,input)
           (reply)
           (put 'tool "- " (herald--tool-summary name input) "\n"))
          (`(note ,text)
           (put 'text "*" text "*\n\n")))))
    (when (eq last 'tool)
      (insert "\n"))))

(defun herald--agy-transcript-path (file)
  "Return where Antigravity CLI transcript FILE really is.
The CLI's status line names the Antigravity app's data directory,
~/.gemini/antigravity, rather than its own, ~/.gemini/antigravity-cli.
Return FILE in the CLI's directory when it is only there."
  (let ((cli (and (stringp file)
                  (replace-regexp-in-string "/\\.gemini/antigravity/brain/"
                                            "/.gemini/antigravity-cli/brain/"
                                            file t t))))
    (if (and cli (not (equal cli file))
             (not (file-exists-p file)) (file-exists-p cli))
        cli
      file)))

(defun herald--transcript-file (buffer)
  "Return the transcript file of the agent in BUFFER.
Signal a `user-error' if it is not an agent or has none yet."
  (let* ((agent (or (herald--buffer-agent buffer)
                    (user-error "%s is not a herald agent" (buffer-name buffer))))
         (file (herald--agy-transcript-path
                (herald--remote-path buffer (herald-agent-transcript agent)))))
    (unless (and (stringp file) (herald--safe-file-p file))
      (user-error "No transcript for %s yet" (buffer-name buffer)))
    file))

(defvar-local herald--transcript-stamp nil
  "File identity (FILE MTIME SIZE) last rendered into this transcript buffer.")

(defun herald--transcript-stamp (file)
  "Return a stamp for FILE's current contents, or nil."
  (when-let* ((attrs (file-attributes (file-truename file))))
    (list file (file-attribute-modification-time attrs)
          (file-attribute-size attrs))))

(defun herald--render-transcript (buffer file &optional force)
  "Fill transcript BUFFER with the conversation in FILE.
Unless FORCE is non-nil, skip rereading when FILE is unchanged."
  (let ((stamp (herald--transcript-stamp file)))
    (with-current-buffer buffer
      (when (or force (not stamp) (not (equal stamp herald--transcript-stamp)))
        (let ((transcript (herald--transcript file))
              (inhibit-read-only t))
          (erase-buffer)
          (herald--insert-transcript (car transcript) (cdr transcript))
          (setq herald--transcript-stamp stamp))))))

(defun herald--live-source (source)
  "Return agent buffer SOURCE, or signal a `user-error' if it was killed."
  (unless (buffer-live-p source)
    (user-error "The agent's buffer has been killed"))
  source)

(defun herald--open-transcript (source)
  "Return the transcript buffer of agent buffer SOURCE, up to date."
  (let* ((file (herald--transcript-file source))
         (buffer (herald--transcript-buffer source)))
    (herald--render-transcript buffer file)
    buffer))

(defun herald--transcript-buffer-name (source)
  "Return the name of the transcript buffer for agent buffer SOURCE."
  (format "*%s transcript*" (string-trim (buffer-name source) "\\*" "\\*")))

(defun herald--transcript-buffer (source)
  "Return the transcript buffer for agent buffer SOURCE, creating it."
  (let ((buffer (get-buffer-create (herald--transcript-buffer-name source))))
    (with-current-buffer buffer
      (unless (eq major-mode herald-transcript-major-mode)
        (funcall herald-transcript-major-mode))
      (herald-transcript-mode 1)
      (setq herald--transcript-source source
            buffer-read-only t))
    buffer))

(defun herald-transcript-refresh ()
  "Reread the conversation into this transcript buffer.
Point stays where it was, or at the end if it was there."
  (interactive)
  (let ((at-end (eobp))
        (pos (point))
        (file (herald--transcript-file
               (herald--live-source herald--transcript-source))))
    (herald--render-transcript (current-buffer) file t)
    (goto-char (if at-end (point-max) (min pos (point-max))))))

;;; The transcript beside the agent's prompt editor

(defcustom herald-transcript-with-prompt t
  "Whether to show an agent's transcript while you edit its prompt.
Claude Code's, Codex's, Pi's and the Antigravity CLI's Ctrl+G open the
prompt in $EDITOR.  When that is emacsclient and you pressed Ctrl+G in
an agent's buffer, the agent's transcript shows above the prompt until
you finish with `server-edit'.
Either way, `herald-transcript-toggle' in the prompt shows or hides
it."
  :type 'boolean)

(defconst herald--prompt-file-regexp
  "/\\(?:claude-prompt-[^/]*\\.md\\|\\.codex/editor/[^/]*\\.md\\|pi-editor-[^/]*/prompt\\.md\\|\\(?:antigravity\\|jetski\\)-prompt-[^/]*\\.txt\\)\\'"
  "Matches the file Claude Code's, Codex's, Pi's or Antigravity's Ctrl+G opens.")

(defvar-local herald--prompt-source nil
  "The agent buffer whose prompt this buffer edits.")

(defvar-local herald--prompt-transcript-window nil
  "The window showing the transcript beside this prompt buffer.")

(defun herald--note-prompt-source ()
  "Record which agent the prompt file being visited is for.
Runs from `server-visit-hook', while the window you pressed Ctrl+G in
is still selected and still shows the agent."
  (when-let* ((file buffer-file-name)
              ((string-match-p herald--prompt-file-regexp file))
              (source (window-buffer (selected-window)))
              ((herald--buffer-agent source)))
    (setq herald--prompt-source source)))

(defun herald--show-prompt-transcript ()
  "Show the agent's transcript above this prompt buffer, at its end."
  (let* ((buffer (herald--open-transcript
                  (herald--live-source herald--prompt-source)))
         (window (display-buffer buffer `((display-buffer-in-direction)
                                          (direction . above)
                                          (window . ,(selected-window))
                                          (window-height . 0.6)))))
    (when window
      (setq herald--prompt-transcript-window window)
      (set-window-parameter window 'herald-beside-prompt t)
      (with-selected-window window
        (goto-char (point-max))
        (recenter -1)))))

(defun herald--prompt-transcript-window ()
  "Return the live transcript window beside this prompt buffer, or nil."
  (let ((window herald--prompt-transcript-window))
    (and (window-live-p window)
         (buffer-local-value 'herald-transcript-mode (window-buffer window))
         window)))

(defun herald--hide-prompt-transcript ()
  "Close the transcript window beside this prompt buffer, if it is open."
  (let ((window (herald--prompt-transcript-window)))
    (setq herald--prompt-transcript-window nil)
    (when window
      (set-window-parameter window 'herald-beside-prompt nil)
      (quit-restore-window window 'bury))))

(defun herald--prompt-opened ()
  "Show the transcript above a prompt buffer emacsclient has just shown.
Runs from `server-switch-hook'."
  (with-current-buffer (window-buffer (selected-window))
    (when (and herald-transcript-with-prompt herald--prompt-source)
      ;; Before the agent's first event there is no transcript to show.
      (ignore-error user-error
        (herald--show-prompt-transcript)))))

(defun herald--prompt-done ()
  "Close the transcript beside the prompt buffer being finished.
Runs from `server-done-hook', also when the prompt buffer is killed."
  (when herald--prompt-source
    (herald--hide-prompt-transcript)))

;;;###autoload
(defun herald-transcript-toggle ()
  "Switch between an agent's terminal and its conversation as Markdown.
In an agent buffer, read the agent's Claude Code, Codex, Pi or
Antigravity transcript into a read-only buffer and show it at the end,
in the same window.  In that transcript buffer, go back to the agent.
In a prompt opened by the agent's Ctrl+G, show or hide the transcript
above it."
  (interactive)
  (cond
   (herald--prompt-source
    (if (herald--prompt-transcript-window)
        (herald--hide-prompt-transcript)
      (herald--show-prompt-transcript)))
   ((and herald-transcript-mode (window-parameter nil 'herald-beside-prompt))
    (set-window-parameter nil 'herald-beside-prompt nil)
    (quit-restore-window nil 'bury))
   (herald-transcript-mode
    (pop-to-buffer (herald--live-source herald--transcript-source)
                   display-buffer--same-window-action))
   (t
    (let ((buffer (herald--open-transcript (current-buffer))))
      (pop-to-buffer buffer display-buffer--same-window-action)
      ;; After display, which may restore this window's old point.
      (goto-char (point-max))))))

(defun herald--current-agent-buffer ()
  "Return the agent buffer for the current context, or nil.
In the board, that is the agent on the current line; in an agent,
transcript or prompt buffer, that agent's buffer."
  (cond
   ((derived-mode-p 'herald-list-mode)
    (when-let* ((agent (herald--line-agent)))
      (herald-agent-buffer agent)))
   ((herald--buffer-agent)
    (current-buffer))
   ((and herald--transcript-source (buffer-live-p herald--transcript-source))
    herald--transcript-source)
   ((and herald--prompt-source (buffer-live-p herald--prompt-source))
    herald--prompt-source)))

;;;###autoload
(defun herald-rename (buffer name)
  "Give agent BUFFER the name NAME, as `herald-launch' would have.
A blank NAME takes the name off.  Interactively, rename the current
agent (or the agent on the current line of the board); outside an
agent, or with a prefix argument, choose one."
  (interactive
   (let ((buffer (or (unless current-prefix-arg
                       (herald--current-agent-buffer))
                     (herald--read-agent-buffer "Rename agent"))))
     (list buffer
           (read-string "Name (empty for none): "
                        (cdr (herald--split-agent-buffer-name buffer))))))
  (let* ((transcript (get-buffer (herald--transcript-buffer-name buffer)))
         (base (car (herald--split-agent-buffer-name buffer)))
         (new-name (herald--agent-buffer-name base name))
         (trimmed (and name (string-trim name))))
    (with-current-buffer buffer
      (setq-local ghostel-buffer-name-function nil)
      (rename-buffer new-name t))
    ;; Keep the block's label on the Rex server in step when connected.
    (when (and (fboundp 'rexel-block-p) (rexel-block-p buffer)
               (fboundp 'rexel-request) (fboundp 'rexel-session-id))
      (when-let* ((sid (rexel-session-id buffer))
                  (bid (rexel-block-id buffer)))
        (rexel-request buffer "session.set_block_label"
                       `((session_id . ,sid)
                         (block_id . ,bid)
                         (label . ,(or trimmed "")))
                       #'ignore)))
    ;; Keep the transcript's name in step, or `t' would make another.
    (when transcript
      (with-current-buffer transcript
        (rename-buffer (herald--transcript-buffer-name buffer) t))))
  (herald--refresh))

;;;###autoload
(defun herald-kill (buffer)
  "Kill the agent in BUFFER and its transcript buffer, after confirming.
Closes its Rex block on the server even when `rexel-kill-buffer-action'
is not `close'.  Interactively, kill the current agent (or the agent on
the current line of the board); outside an agent, or with a prefix
argument, choose one."
  (interactive
   (list (or (unless current-prefix-arg
               (herald--current-agent-buffer))
             (herald--read-agent-buffer "Kill agent"))))
  (when (yes-or-no-p (format "Kill agent in %s? " (buffer-name buffer)))
    (let ((transcript (get-buffer (herald--transcript-buffer-name buffer)))
          ;; Already confirmed, so skip the running-process query and always
          ;; close the block on the Rex server.
          (kill-buffer-query-functions nil)
          (rexel-kill-buffer-action 'close))
      (kill-buffer buffer)
      (when (and transcript (buffer-live-p transcript))
        (kill-buffer transcript)))
    (herald--refresh)))

(defvar-keymap herald-command-map
  "a" #'herald-launch
  "b" #'herald-switch-to-agent
  "k" #'herald-kill
  "l" #'herald-control
  "C-b" #'herald
  "n" #'herald-next
  "r" #'herald-rename
  "t" #'herald-transcript-toggle)

(defconst herald--action-name "herald.report"
  "Rexel client action name for remote/Rex-native agent reports.")

(defun herald--register-action ()
  "Offer `herald.report' on connected Rex servers when `rexel' is loaded."
  (when (fboundp 'rexel-define-action)
    (rexel-define-action
     herald--action-name
     #'herald--action-report
     :title "Report agent status to herald"
     :description "Record a hook or status line event for an agent in a Rex block."
     :args '((type . "object")
             (properties . ((id . ((type . "string")))
                            (event . ((type . "object")))))
             (required . ["event"])))))

(defun herald--unregister-action ()
  "Withdraw `herald.report' from Rex servers when `rexel' is loaded."
  (when (fboundp 'rexel-remove-action)
    (rexel-remove-action herald--action-name)))

(defconst herald--hooks
  '((rexel-block-mode-hook . herald--on-block-open)
    (kill-buffer-hook . herald--forget-current-buffer)
    (window-selection-change-functions . herald--mark-seen)
    (window-buffer-change-functions . herald--mark-seen)
    (window-size-change-functions . herald--sync-control-frame)
    (window-state-change-functions . herald--sync-control-focus)
    (server-visit-hook . herald--note-prompt-source)
    (server-switch-hook . herald--prompt-opened)
    (server-done-hook . herald--prompt-done))
  "Hooks managed by `herald-mode'.")

;;;###autoload
(define-minor-mode herald-mode
  "Track AI agents running in Rex terminal blocks via rexel."
  :global t
  :lighter (:eval herald--lighter)
  (let ((hook-fn (if herald-mode #'add-hook #'remove-hook)))
    (pcase-dolist (`(,hook . ,fn) herald--hooks)
      (funcall hook-fn hook fn)))
  (if herald-mode
      (progn
        (when (and herald-start-server (not (server-running-p)))
          (server-start))
        (advice-add 'ghostel--on-user-input :after #'herald--note-input)
        (if (fboundp 'rexel-define-action)
            (herald--register-action)
          (with-eval-after-load 'rexel
            (when herald-mode
              (herald--register-action))))
        (setq herald--lighter (herald--mode-line)))
    (advice-remove 'ghostel--on-user-input #'herald--note-input)
    (herald--unregister-action)
    (herald--stop-refresh-timer)
    (herald--delete-control-frames)
    (setq herald--lighter "")))

(provide 'herald)
;;; herald.el ends here
