;;; herald-test.el --- Tests for herald -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'herald)
(require 'map)

(defvar ghostel-annotation-function)
(defvar ghostel-buffer-name-function)
(defvar native-comp-enable-subr-trampolines)
(defvar rexel-environment)
(defvar rexel-kill-buffer-action)
(defvar rexel-autostart-server)
(declare-function rexel-block-id "rexel" (&optional buffer))

;; Avoid native-comp trampoline builds when tests cl-letf C primitives.
(when (boundp 'native-comp-enable-subr-trampolines)
  (setq native-comp-enable-subr-trampolines nil))

(defconst herald-test-hook
  (expand-file-name "../bin/herald-hook"
                    (file-name-directory (or load-file-name buffer-file-name))))

(defconst herald-test-statusline
  (expand-file-name "../bin/herald-statusline"
                    (file-name-directory (or load-file-name buffer-file-name))))

(defvar-local herald-test--block-id nil
  "Fake Rex block ID for test buffers.")

(defmacro herald-test-with-terminal (buffers &rest body)
  "Run BODY with BUFFERS bound to fresh Rex block buffers.
BUFFERS is a symbol, or a list of them.  The first buffer is named
\"*herald-test*\" and has block ID \"block:1\"; the Nth after it is
named \"*herald-test-N*\" and has block ID \"block:N\"."
  (declare (indent 1))
  (let* ((buffers (if (listp buffers) buffers (list buffers)))
         (bufs (mapcar (lambda (_) (make-symbol "buf")) buffers)))
    `(let* ((herald--agents (make-hash-table :test #'equal))
            (herald--pending-launches (make-hash-table :test #'equal))
            (herald-notify-function #'ignore)
            ,@(seq-map-indexed
               (lambda (buf i)
                 `(,buf (generate-new-buffer
                         ,(if (= i 0) "*herald-test*"
                            (format "*herald-test-%d*" (1+ i))))))
               bufs)
            ,@(cl-mapcar #'list buffers bufs))
       (unwind-protect
           (cl-letf (((symbol-function 'rexel-block-id)
                      (lambda (&optional buffer)
                        (let ((b (or buffer (current-buffer))))
                          (and (buffer-live-p b)
                               (buffer-local-value 'herald-test--block-id b)))))
                     ((symbol-function 'rexel-block-p)
                      (lambda (&optional buffer)
                        (and (rexel-block-id buffer) t)))
                     ((symbol-function 'rexel-block-buffer)
                      (lambda (id)
                        (seq-find (lambda (b)
                                    (equal (buffer-local-value 'herald-test--block-id b) id))
                                  (buffer-list))))
                     ((symbol-function 'rexel-host) (lambda (&optional _buf) nil))
                     ((symbol-function 'rexel--annotation) (lambda () nil)))
             ,@(seq-map-indexed
                (lambda (buf i)
                  `(with-current-buffer ,buf
                     (setq herald-test--block-id ,(format "block:%d" (1+ i)))))
                bufs)
             ,@body)
         (mapc #'kill-buffer (list ,@bufs))))))

(defun herald-test-report (id &rest fields)
  "Report a hook event with FIELDS, a plist of symbol keys, for ID."
  (herald-report id (json-serialize (map-into fields 'alist))))

(defun herald-test-status (id)
  "Return the status of the agent in Rex block ID."
  (when-let* ((agent (gethash id herald--agents)))
    (herald-agent-status agent)))

(ert-deftest herald-test-event-status ()
  (should (eq (herald--event-status '((hook_event_name . "SessionStart"))) 'idle))
  (should (eq (herald--event-status '((hook_event_name . "UserPromptSubmit"))) 'working))
  (should (eq (herald--event-status '((hook_event_name . "PostToolUse"))) 'working))
  (should (eq (herald--event-status '((hook_event_name . "Notification")
                                          (notification_type . "permission_prompt")))
              'blocked))
  (should (eq (herald--event-status '((hook_event_name . "PostToolUseFailure"))) 'working))
  (should (eq (herald--event-status '((hook_event_name . "Stop"))) 'done))
  (should (eq (herald--event-status '((hook_event_name . "StopFailure"))) 'done))
  (should (eq (herald--event-status '((hook_event_name . "Interrupt"))) 'idle))
  (should (eq (herald--event-status '((hook_event_name . "PermissionRequest"))) 'blocked))
  (should (eq (herald--event-status '((hook_event_name . "SessionEnd"))) 'ended))
  (should (eq (herald--event-status '((hook_event_name . "SessionEnd")
                                          (reason . "prompt_input_exit")))
              'ended))
  (dolist (reason '("clear" "resume"))
    (should-not (herald--event-status `((hook_event_name . "SessionEnd")
                                            (reason . ,reason)))))
  (dolist (type '(nil "permission_prompt" "worker_permission_prompt" "ui_prompt"))
    (should (eq (herald--event-status `((hook_event_name . "Notification")
                                            (notification_type . ,type)))
                'blocked)))
  (dolist (type '("idle_prompt" "auth_success" "elicitation_response"))
    (should-not (herald--event-status `((hook_event_name . "Notification")
                                            (notification_type . ,type)))))
  (should-not (herald--event-status '((hook_event_name . "PostToolUse")
                                          (agent_id . "sub"))))
  (should-not (herald--event-status '((hook_event_name . "PreCompact")))))

(ert-deftest herald-test-report-tracks-lifecycle ()
  (herald-test-with-terminal terminal
    (herald-test-report "block:1" 'hook_event_name "SessionStart" 'cwd "/tmp/project")
    (should (eq (herald-test-status "block:1") 'idle))
    (should (equal (herald-agent-cwd (gethash "block:1" herald--agents)) "/tmp/project"))
    (should (eq (herald-agent-buffer (gethash "block:1" herald--agents)) terminal))
    (herald-test-report "block:1" 'hook_event_name "UserPromptSubmit")
    (should (eq (herald-test-status "block:1") 'working))
    (herald-test-report "block:1" 'hook_event_name "Notification"
                            'notification_type "permission_prompt"
                            'message "Claude needs your permission to use Bash")
    (should (eq (herald-test-status "block:1") 'blocked))
    (should (equal (herald-agent-message (gethash "block:1" herald--agents))
                   "Claude needs your permission to use Bash"))
    (herald-test-report "block:1" 'hook_event_name "PostToolUse")
    (should (eq (herald-test-status "block:1") 'working))
    (should-not (herald-agent-message (gethash "block:1" herald--agents)))
    (herald-test-report "block:1" 'hook_event_name "Stop")
    (should (eq (herald-test-status "block:1") 'done))
    (herald-test-report "block:1" 'hook_event_name "SessionEnd")
    (should-not (gethash "block:1" herald--agents))))

(ert-deftest herald-test-action-report-tracks-lifecycle ()
  (herald-test-with-terminal _terminal
    (should (eq (herald--action-report
                 '((event . ((hook_event_name . "UserPromptSubmit") (cwd . "/tmp/p"))))
                 '((block_id . "block:1")))
                t))
    (should (eq (herald-test-status "block:1") 'working))
    (should (eq (herald--action-report
                 '((id . "block:1")
                   (event . ((hook_event_name . "Stop"))))
                 nil)
                t))
    (should (eq (herald-test-status "block:1") 'done))
    (should-not (herald--action-report
                 '((id . "block:unknown")
                   (event . ((hook_event_name . "Stop"))))
                 nil))))

(ert-deftest herald-test-report-ignores-unknown-terminal ()
  (herald-test-with-terminal _terminal
    (herald-test-report "block:99" 'hook_event_name "Stop")
    (should (= (hash-table-count herald--agents) 0))))

(ert-deftest herald-test-notifies-once-when-not-watching ()
  (herald-test-with-terminal _terminal
    (let* ((notified nil)
           (herald-notify-function
            (lambda (agent) (push (herald-agent-status agent) notified))))
      (herald-test-report "block:1" 'hook_event_name "UserPromptSubmit")
      (herald-test-report "block:1" 'hook_event_name "Notification"
                              'notification_type "permission_prompt")
      (herald-test-report "block:1" 'hook_event_name "Notification"
                              'notification_type "permission_prompt")
      (herald-test-report "block:1" 'hook_event_name "Stop")
      (should (equal notified '(done blocked))))))

(ert-deftest herald-test-done-while-watching-is-idle ()
  (herald-test-with-terminal terminal
    (let* ((notified nil)
           (herald-notify-function (lambda (_agent) (setq notified t))))
      (save-window-excursion
        (set-window-buffer (selected-window) terminal)
        (herald-test-report "block:1" 'hook_event_name "Stop"))
      (should (eq (herald-test-status "block:1") 'idle))
      (should-not notified))))

(ert-deftest herald-test-selecting-buffer-marks-done-seen ()
  (herald-test-with-terminal terminal
    (herald-test-report "block:1" 'hook_event_name "Stop")
    (should (eq (herald-test-status "block:1") 'done))
    (save-window-excursion
      (set-window-buffer (selected-window) terminal)
      (herald--mark-seen))
    (should (eq (herald-test-status "block:1") 'idle))))

(ert-deftest herald-test-killing-buffer-forgets-agent ()
  (herald-test-with-terminal terminal
    (herald-test-report "block:1" 'hook_event_name "Stop")
    (with-current-buffer terminal
      (herald--forget-current-buffer))
    (should-not (gethash "block:1" herald--agents))))

(ert-deftest herald-test-next-prefers-oldest-blocked ()
  (let ((herald--agents (make-hash-table :test #'equal))
        (done (generate-new-buffer "done"))
        (old-blocked (generate-new-buffer "old-blocked"))
        (new-blocked (generate-new-buffer "new-blocked")))
    (unwind-protect
        (progn
          (puthash "block:1" (herald-agent-create
                              :id "block:1" :buffer done :status 'done :changed 1)
                   herald--agents)
          (puthash "block:2" (herald-agent-create
                              :id "block:2" :buffer new-blocked :status 'blocked :changed 3)
                   herald--agents)
          (puthash "block:3" (herald-agent-create
                              :id "block:3" :buffer old-blocked :status 'blocked :changed 2)
                   herald--agents)
          (should (equal (mapcar #'herald-agent-id (herald--sorted-agents))
                         '("block:3" "block:2" "block:1")))
          (save-window-excursion
            (with-current-buffer old-blocked
              (herald-next)
              (should (eq (window-buffer (selected-window)) new-blocked))))
          (should (equal (herald--mode-line) " [2 blocked, 1 done]")))
      (mapc #'kill-buffer (list done old-blocked new-blocked)))))

(ert-deftest herald-test-truncate-left ()
  (should (equal (herald--truncate-left "~/src/api/" 20) "~/src/api/"))
  (let ((cut (herald--truncate-left "~/work/clients/acme/src/api/" 20)))
    (should (equal cut "…ients/acme/src/api/"))
    (should (= (string-width cut) 20))))

(ert-deftest herald-test-board-lists-agents ()
  (herald-test-with-terminal terminal
    (herald-test-report "block:1" 'hook_event_name "Notification"
                            'notification_type "permission_prompt"
                            'message "Needs approval" 'cwd "/tmp/project")
    (save-window-excursion
      (herald)
      (should (string-match-p "blocked.*herald-test.*/tmp/project.*Needs approval"
                              (buffer-string)))
      (goto-char (point-min))
      (herald-list-visit)
      (should (eq (current-buffer) terminal)))
    (kill-buffer herald-buffer-name)))

(ert-deftest herald-test-board-pops-up-at-bottom ()
  (herald-test-with-terminal terminal
    (herald-test-report "block:1" 'hook_event_name "UserPromptSubmit" 'cwd "/tmp")
    (save-window-excursion
      (delete-other-windows)
      (let ((origin (selected-window)))
        (herald)
        (should (eq (current-buffer) (get-buffer herald-buffer-name)))
        (should (window-parameter nil 'herald-popup))
        (should (< (window-height) (window-height origin)))
        (should (eq (window-in-direction 'above) origin))
        (goto-char (point-min))
        (herald-list-visit)
        (should (one-window-p))
        (should (eq (selected-window) origin))
        (should (eq (window-buffer origin) terminal))))
    (kill-buffer herald-buffer-name)))

(ert-deftest herald-test-control-shows-board-above-current-buffer ()
  (herald-test-with-terminal terminal
    (herald-test-report "block:1" 'hook_event_name "UserPromptSubmit" 'cwd "/tmp")
    (let ((other (generate-new-buffer "*herald-test-other*")))
      (unwind-protect
          (save-window-excursion
            (delete-other-windows)
            (switch-to-buffer other)
            (split-window-right)
            (herald-control)
            (let ((board (selected-window))
                  (below (window-in-direction 'below)))
              (should (eq (current-buffer) (get-buffer herald-buffer-name)))
              (should (= (length (window-list)) 2))
              (should (eq (window-parameter board 'herald-control) below))
              ;; Keeps the current buffer below until RET or o.
              (should (eq (window-buffer below) other))
              (should (< (window-height board) (window-height below)))
              ;; Agent events leave its size alone, and so the window below's.
              (with-selected-window board
                (enlarge-window 3))
              (let ((height (window-height below)))
                (herald-test-report "block:1" 'hook_event_name "Stop")
                (should (= (window-height below) height)))
              (herald-list-visit)
              (should (eq (selected-window) below))
              (should (eq (window-buffer below) terminal))
              ;; Calling it again from the board puts the windows back as they were.
              (select-window board)
              (herald-control)
              (should (= (length (window-list)) 2))
              (should (eq (window-buffer (selected-window)) other))
              (should-not (herald--control-board-window))
              ;; Called again from the agent, it keeps the agent.
              (let ((origin (selected-window)))
                (herald-control)
                (herald-list-visit)
                (herald-control)
                (should-not (herald--control-board-window))
                (should (= (length (window-list)) 2))
                (should (eq (selected-window) origin))
                (should (eq (window-buffer origin) terminal)))
              ;; q in the board closes the board and stays in the window below.
              (switch-to-buffer other)
              (herald-control)
              (let ((below (window-parameter nil 'herald-control)))
                (herald-list-quit)
                (should (one-window-p))
                (should (eq (selected-window) below))
                (should (eq (window-buffer) other))
                (should-not (herald--control-board-window)))
              ;; Called from the popup board, it keeps the underlying buffer below.
              (switch-to-buffer other)
              (herald)
              (herald-control)
              (let ((below (window-parameter nil 'herald-control)))
                (should (eq (window-buffer below) other))
                (herald-list-display)
                (should (eq (window-buffer below) terminal))
                (herald-list-quit)
                (should (eq (window-buffer) terminal)))))
        (kill-buffer other)))
    (kill-buffer herald-buffer-name)))

(ert-deftest herald-test-control-shows-agent-on-request ()
  (herald-test-with-terminal (first second)
    (herald-test-report "block:1" 'hook_event_name "Notification"
                            'notification_type "permission_prompt")
    (herald-test-report "block:2" 'hook_event_name "UserPromptSubmit")
    (save-window-excursion
      (delete-other-windows)
      (switch-to-buffer second)
      (herald-control)
      (let ((below (window-parameter nil 'herald-control)))
        ;; Starts on the current buffer's agent, not the first row.
        (should (equal (tabulated-list-get-id) "block:2"))
        (should (eq (window-buffer below) second))
        ;; Moving the cursor alone changes nothing below.
        (goto-char (point-min))
        (should (eq (window-buffer below) second))
        (herald-list-display)
        (should (eq (window-buffer below) first))
        ;; o does the same as C-o.
        (should (eq (keymap-lookup herald-list-mode-map "o") #'herald-list-display))
        (should (eq (keymap-lookup herald-list-mode-map "C-o") #'herald-list-display))
        (should (eq (window-buffer) (get-buffer herald-buffer-name)))
        (herald-control-quit)))
    (kill-buffer herald-buffer-name)))

(ert-deftest herald-test-control-open-frame-parameters ()
  (let* ((parent (selected-frame))
         (board (herald--board))
         (captured-params nil)
         (shown nil)
         (hooks-during-make nil))
    (unwind-protect
        (cl-letf (((symbol-function 'make-frame)
                   (lambda (params)
                     (setq captured-params params
                           hooks-during-make (list before-make-frame-hook
                                                   after-make-frame-functions
                                                   inhibit-redisplay
                                                   frame-inhibit-implied-resize))
                     'fake-child))
                  ((symbol-function 'frame-root-window)
                   (lambda (&optional f)
                     (if (eq f 'fake-child) 'fake-root (frame-selected-window f))))
                  ((symbol-function 'window-buffer)
                   (lambda (&optional w)
                     (if (eq w 'fake-root) nil (current-buffer))))
                  ((symbol-function 'set-window-buffer)
                   (lambda (win buf &optional _)
                     (setq shown (cons win buf)))))
          (should (eq (herald--open-control-frame parent board) 'fake-child))
          (should (equal shown (cons 'fake-root board)))
          (should (equal hooks-during-make '(nil nil t t)))
          (should (eq (alist-get 'parent-frame captured-params) parent))
          (should (eq (alist-get 'herald-control-frame captured-params) t))
          (should (eq (alist-get 'minibuffer captured-params)
                      (minibuffer-window parent)))
          (should (null (alist-get 'visibility captured-params)))
          (should (eq (alist-get 'undecorated captured-params) t))
          (should (null (alist-get 'fullscreen captured-params)))
          (should (eq (alist-get 'no-other-frame captured-params) t))
          (should (eq (alist-get 'skip-taskbar captured-params) t))
          (should (eq (alist-get 'desktop-dont-save captured-params) t))
          (should (= (alist-get 'menu-bar-lines captured-params) 0))
          (should (= (alist-get 'tool-bar-lines captured-params) 0))
          (should (= (alist-get 'tab-bar-lines captured-params) 0))
          (should (null (alist-get 'vertical-scroll-bars captured-params)))
          (should (null (alist-get 'horizontal-scroll-bars captured-params)))
          (should (= (alist-get 'border-width captured-params) 0))
          (should (= (alist-get 'child-frame-border-width captured-params) 1))
          (should (eq (alist-get 'unsplittable captured-params) t))
          (should (eq (alist-get 'z-group captured-params) 'above)))
      (kill-buffer board))))

(ert-deftest herald-test-control-open-frame-pgtk-parameters ()
  (let* ((parent (selected-frame))
         (board (herald--board))
         (captured-params nil))
    (unwind-protect
        (cl-letf (((symbol-function 'framep-on-display)
                   (lambda (&optional _) 'pgtk))
                  ((symbol-function 'make-frame)
                   (lambda (params)
                     (setq captured-params params)
                     'fake-child))
                  ((symbol-function 'frame-root-window)
                   (lambda (&optional f)
                     (if (eq f 'fake-child) 'fake-root (frame-selected-window f))))
                  ((symbol-function 'window-buffer)
                   (lambda (&optional w)
                     (if (eq w 'fake-root) nil (current-buffer))))
                  ((symbol-function 'set-window-buffer) #'ignore))
          (should (eq (herald--open-control-frame parent board) 'fake-child))
          (should (eq (alist-get 'no-accept-focus captured-params) t))
          (should (eq (alist-get 'no-focus-on-map captured-params) t)))
      (kill-buffer board))))

(ert-deftest herald-test-control-pgtk-redirected-focus ()
  (herald-test-with-terminal (_first second)
    (herald-test-report "block:1" 'hook_event_name "Notification"
                        'notification_type "permission_prompt")
    (herald-test-report "block:2" 'hook_event_name "UserPromptSubmit")
    (let* ((parent (selected-frame))
           (child 'fake-pgtk-child)
           (child-live nil)
           (child-visible nil)
           (child-params '((no-accept-focus . t) (no-focus-on-map . t)))
           (board-win 'fake-pgtk-board-win)
           (board-buf nil)
           (board-params nil)
           (in-board nil)
           (parent-focus nil)
           (focus-calls nil)
           (mini-active nil)
           (real-window-frame (symbol-function 'window-frame))
           (real-window-live-p (symbol-function 'window-live-p))
           (real-window-parameter (symbol-function 'window-parameter))
           (real-set-window-parameter (symbol-function 'set-window-parameter))
           (real-set-window-point (symbol-function 'set-window-point))
           (real-selected-window (symbol-function 'selected-window))
           (real-selected-frame (symbol-function 'selected-frame))
           (real-frame-root-window (symbol-function 'frame-root-window))
           (real-frame-live-p (symbol-function 'frame-live-p))
           (real-frame-parent (symbol-function 'frame-parent))
           (real-frame-parameter (symbol-function 'frame-parameter))
           (real-set-frame-parameter (symbol-function 'set-frame-parameter))
           (real-frame-visible-p (symbol-function 'frame-visible-p)))
      (cl-letf (((symbol-function 'herald--control-use-child-frame-p)
                 (lambda (&optional _) t))
                ((symbol-function 'herald--open-control-frame)
                 (lambda (_p buf)
                   (setq child-live t
                         board-buf buf)
                   child))
                ((symbol-function 'herald--control-frame-p)
                 (lambda (f) (and child-live (eq f child))))
                ((symbol-function 'herald--control-parent-frame)
                 (lambda (&optional f)
                   (if (eq (or f (if in-board child parent)) child)
                       parent
                     (or f parent))))
                ((symbol-function 'herald--control-cached-frame)
                 (lambda (&optional _) (and child-live child)))
                ((symbol-function 'herald--fit-control-frame) #'ignore)
                ((symbol-function 'make-frame-visible)
                 (lambda (f)
                   (should (eq f child))
                   (setq child-visible t)))
                ((symbol-function 'make-frame-invisible)
                 (lambda (f &optional _)
                   (should (eq f child))
                   (setq child-visible nil
                         in-board nil)))
                ((symbol-function 'delete-frame)
                 (lambda (f &optional _)
                   (should (eq f child))
                   (setq child-live nil
                         child-visible nil
                         in-board nil)))
                ((symbol-function 'select-frame-set-input-focus)
                 (lambda (f &optional _)
                   (push f focus-calls)
                   (setq in-board (eq f child))))
                ((symbol-function 'select-frame)
                 (lambda (f &optional _)
                   (setq in-board (eq f child))
                   f))
                ((symbol-function 'frame-focus)
                 (lambda (&optional f)
                   (when (eq (or f (if in-board child parent)) parent)
                     parent-focus)))
                ((symbol-function 'redirect-frame-focus)
                 (lambda (f &optional target)
                   (should (eq f parent))
                   (setq parent-focus target)))
                ((symbol-function 'active-minibuffer-window)
                 (lambda () mini-active))
                ((symbol-function 'select-window)
                 (lambda (w &optional _norecord)
                   (if (eq w board-win)
                       (progn
                         (setq in-board t)
                         (set-buffer board-buf)
                         board-win)
                     (setq in-board nil)
                     (set-buffer (window-buffer w))
                     w)))
                ((symbol-function 'selected-window)
                 (lambda () (if in-board board-win (funcall real-selected-window))))
                ((symbol-function 'selected-frame)
                 (lambda () (if in-board child (funcall real-selected-frame))))
                ((symbol-function 'window-frame)
                 (lambda (&optional w)
                   (if (eq (or w (if in-board board-win)) board-win)
                       child
                     (funcall real-window-frame w))))
                ((symbol-function 'window-live-p)
                 (lambda (w) (or (and child-live (eq w board-win))
                                 (funcall real-window-live-p w))))
                ((symbol-function 'frame-root-window)
                 (lambda (&optional f)
                   (if (eq f child) board-win (funcall real-frame-root-window f))))
                ((symbol-function 'frame-live-p)
                 (lambda (f) (or (and child-live (eq f child))
                                 (funcall real-frame-live-p f))))
                ((symbol-function 'frame-parent)
                 (lambda (&optional f)
                   (if (eq f child) parent (funcall real-frame-parent f))))
                ((symbol-function 'frame-parameter)
                 (lambda (f param)
                   (if (eq f child)
                       (alist-get param child-params)
                     (funcall real-frame-parameter f param))))
                ((symbol-function 'set-frame-parameter)
                 (lambda (f param val)
                   (if (eq f child)
                       (setf (alist-get param child-params) val)
                     (funcall real-set-frame-parameter f param val))))
                ((symbol-function 'frame-visible-p)
                 (lambda (f) (if (eq f child) child-visible
                               (funcall real-frame-visible-p f))))
                ((symbol-function 'window-parameter)
                 (lambda (w param)
                   (if (eq (or w (if in-board board-win)) board-win)
                       (alist-get param board-params)
                     (funcall real-window-parameter w param))))
                ((symbol-function 'set-window-parameter)
                 (lambda (w param val)
                   (if (eq (or w (if in-board board-win)) board-win)
                       (setf (alist-get param board-params) val)
                     (funcall real-set-window-parameter w param val))))
                ((symbol-function 'set-window-point)
                 (lambda (w pos)
                   (if (eq w board-win)
                       (with-current-buffer board-buf (goto-char pos))
                     (funcall real-set-window-point w pos))))
                ((symbol-function 'herald--delete-control-frames)
                 (lambda ()
                   (when child-live
                     (herald--delete-control-frame child)))))
        (save-window-excursion
          (delete-other-windows)
          (switch-to-buffer second)
          ;; Opening redirects parent -> child without moving OS focus.
          (herald-control)
          (should in-board)
          (should (eq parent-focus child))
          (should-not focus-calls)
          ;; Entering minibuffer on parent keeps parent-to-parent redirect intact.
          (setq in-board nil
                parent-focus parent
                mini-active 'fake-mini)
          (herald--sync-control-focus parent)
          (should (eq parent-focus parent))
          ;; Leaving minibuffer back to parent clears redirect.
          (setq mini-active nil)
          (herald--sync-control-focus parent)
          (should-not parent-focus)
          ;; Clicking into child restores parent -> child redirect.
          (setq in-board t)
          (herald--sync-control-focus child)
          (should (eq parent-focus child))
          ;; Visiting an agent clears redirect and does not call OS focus.
          (herald-list-visit)
          (should-not in-board)
          (should-not parent-focus)
          (should-not focus-calls)
          ;; Refocusing board redirects again.
          (herald)
          (should in-board)
          (should (eq parent-focus child))
          (should-not focus-calls)
          ;; q hides child, clears redirect, selects parent without OS focus.
          (herald-list-quit)
          (should-not child-visible)
          (should-not in-board)
          (should-not parent-focus)
          (should-not focus-calls)
          ;; Reopen and kill board buffer: deletion clears redirect too.
          (herald-control)
          (should (eq parent-focus child))
          (kill-buffer herald-buffer-name)
          (should-not child-live)
          (should-not parent-focus)
          (should-not focus-calls))))
    (when (get-buffer herald-buffer-name)
      (kill-buffer herald-buffer-name))))

(ert-deftest herald-test-control-child-frame-does-not-resize-agent ()
  (herald-test-with-terminal (first second)
    (herald-test-report "block:1" 'hook_event_name "Notification"
                            'notification_type "permission_prompt")
    (herald-test-report "block:2" 'hook_event_name "UserPromptSubmit")
    (let* ((parent (selected-frame))
           (child 'fake-child-frame)
           (child-live nil)
           (child-visible nil)
           (child-params nil)
           (board-win 'fake-board-window)
           (board-buf nil)
           (board-params nil)
           (in-board nil)
           (events nil)
           (real-window-frame (symbol-function 'window-frame))
           (real-window-live-p (symbol-function 'window-live-p))
           (real-window-list (symbol-function 'window-list))
           (real-window-parameter (symbol-function 'window-parameter))
           (real-set-window-parameter (symbol-function 'set-window-parameter))
           (real-set-window-point (symbol-function 'set-window-point))
           (real-selected-window (symbol-function 'selected-window))
           (real-selected-frame (symbol-function 'selected-frame))
           (real-frame-root-window (symbol-function 'frame-root-window))
           (real-frame-live-p (symbol-function 'frame-live-p))
           (real-frame-parent (symbol-function 'frame-parent))
           (real-frame-parameter (symbol-function 'frame-parameter))
           (real-set-frame-parameter (symbol-function 'set-frame-parameter))
           (real-frame-visible-p (symbol-function 'frame-visible-p)))
      (cl-letf (((symbol-function 'herald--control-use-child-frame-p)
                 (lambda (&optional _) t))
                ((symbol-function 'herald--open-control-frame)
                 (lambda (p buf)
                   (should (eq p parent))
                   (push (if child-live 'reuse 'open) events)
                   (setq child-live t
                         board-buf buf)
                   child))
                ((symbol-function 'herald--control-frame-p)
                 (lambda (f) (and child-live (eq f child))))
                ((symbol-function 'herald--control-parent-frame)
                 (lambda (&optional f)
                   (if (eq (or f (if in-board child parent)) child)
                       parent
                     (or f parent))))
                ((symbol-function 'herald--control-cached-frame)
                 (lambda (&optional _) (and child-live child)))
                ((symbol-function 'herald--fit-control-frame)
                 (lambda (f p)
                   (should (eq f child))
                   (should (eq p parent))
                   (push 'fit events)))
                ((symbol-function 'make-frame-visible)
                 (lambda (f)
                   (should (eq f child))
                   (setq child-visible t)
                   (push 'visible events)))
                ((symbol-function 'make-frame-invisible)
                 (lambda (f &optional _)
                   (should (eq f child))
                   (setq child-visible nil
                         in-board nil)
                   (push 'invisible events)))
                ((symbol-function 'delete-frame)
                 (lambda (f &optional _)
                   (should (eq f child))
                   (push 'delete-frame events)
                   (setq child-live nil
                         child-visible nil
                         in-board nil)))
                ((symbol-function 'select-frame-set-input-focus)
                 (lambda (f &optional _)
                   (push (list 'focus f) events)))
                ((symbol-function 'herald--select-window)
                 (lambda (w)
                   (if (eq w board-win)
                       (progn
                         (push (list 'focus child) events)
                         (setq in-board t)
                         (set-buffer board-buf)
                         board-win)
                     (push (list 'focus parent) events)
                     (setq in-board nil)
                     (select-window w))))
                ((symbol-function 'frame-live-p)
                 (lambda (f) (if (eq f child) child-live (funcall real-frame-live-p f))))
                ((symbol-function 'frame-visible-p)
                 (lambda (f) (if (eq f child) child-visible (funcall real-frame-visible-p f))))
                ((symbol-function 'frame-parent)
                 (lambda (&optional f)
                   (if (eq f child) parent (funcall real-frame-parent f))))
                ((symbol-function 'frame-parameter)
                 (lambda (f param)
                   (if (eq f child)
                       (alist-get param child-params)
                     (funcall real-frame-parameter f param))))
                ((symbol-function 'set-frame-parameter)
                 (lambda (f param val)
                   (if (eq f child)
                       (setf (alist-get param child-params) val)
                     (funcall real-set-frame-parameter f param val))))
                ((symbol-function 'frame-root-window)
                 (lambda (&optional f)
                   (if (eq f child) board-win (funcall real-frame-root-window f))))
                ((symbol-function 'window-frame)
                 (lambda (&optional w)
                   (if (eq (or w (and in-board board-win)) board-win)
                       child
                     (funcall real-window-frame w))))
                ((symbol-function 'window-live-p)
                 (lambda (w) (if (eq w board-win) child-live (funcall real-window-live-p w))))
                ((symbol-function 'window-list)
                 (lambda (&optional f mini win)
                   (if (eq f child)
                       (and child-live (list board-win))
                     (funcall real-window-list f mini win))))
                ((symbol-function 'window-parameter)
                 (lambda (w param)
                   (if (eq (or w (and in-board board-win)) board-win)
                       (alist-get param board-params)
                     (funcall real-window-parameter w param))))
                ((symbol-function 'set-window-parameter)
                 (lambda (w param val)
                   (if (eq (or w (and in-board board-win)) board-win)
                       (setf (alist-get param board-params) val)
                     (funcall real-set-window-parameter w param val))))
                ((symbol-function 'set-window-point)
                 (lambda (w pos)
                   (if (eq w board-win) pos (funcall real-set-window-point w pos))))
                ((symbol-function 'selected-window)
                 (lambda () (if in-board board-win (funcall real-selected-window))))
                ((symbol-function 'selected-frame)
                 (lambda () (if in-board child (funcall real-selected-frame))))
                ((symbol-function 'herald--delete-control-frames)
                 (lambda ()
                   (when child-live
                     (herald--delete-control-frame child)))))
        (save-window-excursion
          (delete-other-windows)
          (switch-to-buffer second)
          (let ((agent-win (funcall real-selected-window))
                (orig-height (window-height)))
            ;; Opening C-c a l does not split or resize the agent window.
            (herald-control)
            (should child-live)
            (should child-visible)
            (should (= (length (funcall real-window-list parent 'no-minibuf)) 1))
            (should (= (window-height agent-win) orig-height))
            (should (eq (selected-window) board-win))
            (should (eq (current-buffer) (get-buffer herald-buffer-name)))
            (should (equal (tabulated-list-get-id) "block:2"))
            ;; Fitted before made visible so the child frame does not flash.
            (let ((order (nreverse (mapcar (lambda (e) (if (consp e) (car e) e)) events))))
              (should (equal order '(open fit visible focus))))
            ;; o updates the agent window below without leaving the board.
            (goto-char (point-min))
            (herald-list-display)
            (should (eq (window-buffer agent-win) first))
            (should (eq (selected-window) board-win))
            ;; RET visits the agent on the parent frame and keeps the child frame open.
            (setq events nil)
            (herald-list-visit)
            (should child-visible)
            (should (eq (selected-window) agent-win))
            (should (eq (window-buffer agent-win) first))
            (should (member (list 'focus parent) events))
            (should (eq (herald--control-board-window) board-win))
            ;; C-c a C-b refocuses the open control child frame instead of popping up.
            (setq events nil)
            (herald)
            (should (eq (selected-window) board-win))
            (should (member (list 'focus child) events))
            ;; C-x o (other-window) cycles between the child frame and parent window.
            (other-window 1)
            (should (eq (selected-window) agent-win))
            (other-window 1)
            (should (eq (selected-window) board-win))
            (other-window -1)
            (should (eq (selected-window) agent-win))
            ;; C-c a l from the agent hides the child frame for reuse and keeps the agent.
            (setq events nil)
            (let ((restored-config nil))
              (cl-letf (((symbol-function 'set-window-configuration)
                         (lambda (&rest _) (setq restored-config t))))
                (herald-control))
              ;; Single-window parent skips set-window-configuration on quit.
              (should-not restored-config))
            (should child-live)
            (should-not child-visible)
            (should-not (herald--control-board-window))
            (should-not (window-parameter agent-win 'other-window))
            (should (= (window-height agent-win) orig-height))
            (should (eq (window-buffer agent-win) first))
            (should (member 'invisible events))
            ;; Reopening reuses the hidden child frame without recreating it.
            (setq events nil)
            (herald-control)
            (should child-visible)
            (should (member 'reuse events))
            ;; q hides the child frame, focuses parent, and stays on the agent.
            (setq events nil)
            (herald-list-quit)
            (should child-live)
            (should-not child-visible)
            (should-not (herald--control-board-window))
            (should-not (window-parameter agent-win 'other-window))
            (should (eq (selected-window) agent-win))
            (should (= (window-height agent-win) orig-height))
            (should (member 'invisible events))
            (should (member (list 'focus parent) events))
            ;; Parent resize syncs the child frame's geometry.
            (herald-control)
            (setq events nil)
            (herald--sync-control-frame parent)
            (should (equal events '(fit)))
            ;; Killing the board buffer deletes the cached control child frame.
            (kill-buffer herald-buffer-name)
            (should-not child-live)))))
    (when (get-buffer herald-buffer-name)
      (kill-buffer herald-buffer-name))))

(ert-deftest herald-test-refresh-skips-hidden-board-and-unchanged-lighter ()
  (herald-test-with-terminal terminal
    (herald-test-report "block:1" 'hook_event_name "UserPromptSubmit" 'cwd "/tmp")
    (let ((board (herald--board))
          (redraws 0)
          (mode-line-updates 0))
      (unwind-protect
          (save-window-excursion
            (delete-other-windows)
            (switch-to-buffer terminal)
            (cl-letf* ((orig-redraw (symbol-function 'herald--redraw-board))
                       ((symbol-function 'herald--redraw-board)
                        (lambda (b)
                          (cl-incf redraws)
                          (funcall orig-redraw b)))
                       ((symbol-function 'force-mode-line-update)
                        (lambda (&optional _) (cl-incf mode-line-updates))))
              ;; Token update while board is hidden and lighter stays "".
              (herald-test-report "block:1" 'hook_event_name "Info"
                                  'context_tokens 1000 'context_percent 5)
              (should (= redraws 0))
              (should (= mode-line-updates 0))
              (should herald--board-stale)
              ;; Status change to blocked updates the lighter once.
              (herald-test-report "block:1" 'hook_event_name "Notification"
                                  'notification_type "permission_prompt")
              (should (= redraws 0))
              (should (= mode-line-updates 1))
              ;; Switching manually to the stale board redraws it.
              (switch-to-buffer board)
              (herald--mark-seen)
              (should (= redraws 1))
              (should-not herald--board-stale)))
        (when (buffer-live-p board)
          (kill-buffer board))))))

(ert-deftest herald-test-control-child-frame-can-be-disabled ()
  (herald-test-with-terminal terminal
    (herald-test-report "block:1" 'hook_event_name "UserPromptSubmit" 'cwd "/tmp")
    (let ((herald-control-child-frame nil))
      (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional _) t)))
        (should-not (herald--control-use-child-frame-p))
        (save-window-excursion
          (delete-other-windows)
          (switch-to-buffer terminal)
          (herald-control)
          (should (= (length (window-list)) 2))
          (should-not (herald--control-child-frame))
          (herald-control-quit))))
    (kill-buffer herald-buffer-name)))

(ert-deftest herald-test-board-next-attention ()
  (herald-test-with-terminal (first _second _third)
    ;; Sorted: block:1 blocked, block:3 done, block:2 working.
    (herald-test-report "block:1" 'hook_event_name "Notification"
                            'notification_type "permission_prompt")
    (herald-test-report "block:2" 'hook_event_name "UserPromptSubmit")
    (herald-test-report "block:3" 'hook_event_name "Stop")
    (save-window-excursion
      (delete-other-windows)
      (switch-to-buffer first)
      (herald-control)
      (let ((below (window-parameter nil 'herald-control)))
        ;; Skips to agents needing attention, wrapping around, and
        ;; leaves the window below alone.
        (herald-list-next-attention)
        (should (equal (tabulated-list-get-id) "block:3"))
        (herald-list-next-attention)
        (should (equal (tabulated-list-get-id) "block:1"))
        (forward-line 2)
        (herald-list-next-attention)
        (should (equal (tabulated-list-get-id) "block:1"))
        (should (eq (window-buffer below) first))
        (herald-control-quit)))
    (kill-buffer herald-buffer-name)))

(ert-deftest herald-test-board-status-opens-directory-below ()
  (herald-test-with-terminal terminal
    (herald-test-report "block:1" 'hook_event_name "UserPromptSubmit"
                            'cwd temporary-file-directory)
    (let ((opened nil)
          (directory (file-name-as-directory temporary-file-directory)))
      (cl-letf (((symbol-function 'dired)
                 (lambda (directory) (setq opened (list 'dired directory
                                                        (selected-window)))))
                ((symbol-function 'magit-toplevel) (lambda (&rest _) nil)))
        (save-window-excursion
          (delete-other-windows)
          (switch-to-buffer terminal)
          (herald-control)
          (let ((below (window-parameter nil 'herald-control)))
            (herald-list-status)
            (should (equal opened (list 'dired directory below)))
            ;; j opens Dired there whether or not it is in Git.
            (select-window (window-in-direction 'above))
            (setq opened nil)
            (cl-letf (((symbol-function 'magit-toplevel) (lambda (&rest _) "/repo/")))
              (herald-list-dired))
            (should (equal opened (list 'dired directory below)))
            (herald-control-quit)))
        (cl-letf (((symbol-function 'magit-toplevel) (lambda (&rest _) "/repo/"))
                  ((symbol-function 'magit-status-setup-buffer)
                   (lambda (directory)
                     (setq opened (list 'magit directory
                                        display-buffer-overriding-action))))
                  ((symbol-function 'require) (lambda (&rest _) t)))
          (save-window-excursion
            (herald)
            (herald-list-status)
            ;; In the window the board was called from, not another.
            (should (equal opened (list 'magit directory
                                        '(display-buffer-same-window))))))))
    (kill-buffer herald-buffer-name)))

(ert-deftest herald-test-board-renames-agent ()
  (herald-test-with-terminal terminal
    (herald-test-report "block:1" 'hook_event_name "UserPromptSubmit")
    (let ((label-calls nil))
      (cl-letf (((symbol-function 'rexel-session-id) (lambda (&optional _) "session:1"))
                ((symbol-function 'rexel-request)
                 (lambda (_target method payload &optional _cb)
                   (push (list method payload) label-calls))))
        (with-current-buffer terminal
          (rename-buffer "*pi: project*<2>" t))
        (herald-list-rename terminal " tests ")
        (should (equal (buffer-name terminal) "*pi: project (tests)*"))
        (with-current-buffer terminal
          (should-not ghostel-buffer-name-function))
        (should (equal (car label-calls)
                       '("session.set_block_label"
                         ((session_id . "session:1")
                          (block_id . "block:1")
                          (label . "tests")))))
        (herald-list-rename terminal "other")
        (should (equal (buffer-name terminal) "*pi: project (other)*"))
        (herald-list-rename terminal "")
        (should (equal (buffer-name terminal) "*pi: project*"))
        ;; Its transcript buffer follows.
        (let ((transcript (herald--transcript-buffer terminal)))
          (unwind-protect
              (progn
                (herald-list-rename terminal "x")
                (should (eq (herald--transcript-buffer terminal) transcript))
                (should (equal (buffer-name transcript) "*pi: project (x) transcript*")))
            (kill-buffer transcript)))
        ;; Interactively, it offers the current name.
        (herald-list-rename terminal "tests")
        (herald)
        (unwind-protect
            (progn
              (goto-char (point-min))
              (cl-letf (((symbol-function 'read-string)
                         (lambda (_prompt initial) (concat initial "-2"))))
                (call-interactively #'herald-list-rename))
              (should (equal (buffer-name terminal) "*pi: project (tests-2)*"))
              (should (string-match-p "pi: project (tests-2)" (buffer-string))))
          (quit-window)
          (kill-buffer herald-buffer-name))))))

(ert-deftest herald-test-rename-command ()
  (should (eq (keymap-lookup herald-command-map "r") #'herald-rename))
  (herald-test-with-terminal (first second)
    (herald-test-report "block:1" 'hook_event_name "UserPromptSubmit")
    (herald-test-report "block:2" 'hook_event_name "UserPromptSubmit")
    (with-current-buffer first
      (rename-buffer "*claude: project*" t))
    (with-current-buffer second
      (rename-buffer "*pi: project*" t))
    (let (picked)
      (cl-letf (((symbol-function 'herald--read-agent-buffer)
                 (lambda (_prompt) (setq picked t) second))
                ((symbol-function 'read-string)
                 (lambda (_prompt initial)
                   (if initial (concat initial "-2") "api"))))
        ;; In an agent buffer, renames that agent without prompting to pick.
        (with-current-buffer first
          (call-interactively #'herald-rename))
        (should-not picked)
        (should (equal (buffer-name first) "*claude: project (api)*"))
        ;; In its transcript buffer, renames the source agent and transcript.
        (let ((transcript (herald--transcript-buffer first)))
          (unwind-protect
              (progn
                (with-current-buffer transcript
                  (call-interactively #'herald-rename))
                (should-not picked)
                (should (equal (buffer-name first) "*claude: project (api-2)*"))
                (should (equal (buffer-name transcript)
                               "*claude: project (api-2) transcript*")))
            (kill-buffer transcript)))
        ;; With a prefix argument in an agent buffer, picks another agent.
        (with-current-buffer first
          (let ((current-prefix-arg '(4)))
            (call-interactively #'herald-rename)))
        (should picked)
        (should (equal (buffer-name second) "*pi: project (api)*"))
        ;; Outside an agent buffer, picks an agent to rename.
        (setq picked nil)
        (with-temp-buffer
          (call-interactively #'herald-rename))
        (should picked)
        (should (equal (buffer-name second) "*pi: project (api-2)*"))
        ;; On the board, renames the agent on the current line.
        (setq picked nil)
        (save-window-excursion
          (herald)
          (goto-char (point-min))
          (call-interactively #'herald-rename)
          (quit-window))
        (should-not picked)
        (should (equal (buffer-name first) "*claude: project (api-2-2)*"))
        (kill-buffer herald-buffer-name)))))

(ert-deftest herald-test-refresh-tick-keeps-popup-size ()
  (herald-test-with-terminal _terminal
    (herald-test-report "block:1" 'hook_event_name "UserPromptSubmit")
    (let ((herald-refresh-interval nil))
      (save-window-excursion
        (delete-other-windows)
        (herald)
        (enlarge-window 5)
        (let ((height (window-height)))
          (herald--refresh-tick)
          (should (= (window-height) height))
          (herald--refresh)
          (should (< (window-height) height)))))
    (kill-buffer herald-buffer-name)))

(ert-deftest herald-test-board-shows-blocked-message-as-title ()
  (herald-test-with-terminal terminal
    (herald-test-report "block:1" 'hook_event_name "Notification"
                            'notification_type "permission_prompt"
                            'message "Needs approval" 'cwd "/tmp")
    (with-current-buffer terminal
      (setq-local ghostel-title "✳ Fix login bug"))
    (save-window-excursion
      (herald)
      ;; Blocked, it shows what it is waiting for in place of its title.
      (should (string-match-p "Needs approval" (buffer-string)))
      (should-not (string-match-p "Fix login bug" (buffer-string)))
      (herald-test-report "block:1" 'hook_event_name "UserPromptSubmit" 'cwd "/tmp")
      (with-current-buffer herald-buffer-name
        (should-not (string-match-p "Needs approval" (buffer-string)))
        (should (string-match-p "Fix login bug" (buffer-string)))))
    (kill-buffer herald-buffer-name)))

(ert-deftest herald-test-board-kills-agent ()
  (herald-test-with-terminal terminal
    (herald-test-report "block:1" 'hook_event_name "UserPromptSubmit" 'cwd "/tmp")
    (let ((rexel-kill-buffer-action 'keep)
          (seen-kill-action nil))
      (with-current-buffer terminal
        (add-hook 'kill-buffer-hook
                  (lambda () (setq seen-kill-action rexel-kill-buffer-action))
                  nil t))
      (save-window-excursion
        (herald)
        (goto-char (point-min))
        (cl-letf (((symbol-function 'yes-or-no-p) #'ignore))
          (herald-list-kill))
        (should (buffer-live-p terminal))
        (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t)))
          (herald-list-kill))
        (should-not (buffer-live-p terminal))
        (should (eq seen-kill-action 'close))
        (should (= (buffer-size) 0))))
    (kill-buffer herald-buffer-name)))

(ert-deftest herald-test-kill-command ()
  (should (eq (keymap-lookup herald-command-map "k") #'herald-kill))
  (herald-test-with-terminal (first second third)
    (herald-test-report "block:1" 'hook_event_name "UserPromptSubmit")
    (herald-test-report "block:2" 'hook_event_name "UserPromptSubmit")
    (herald-test-report "block:3" 'hook_event_name "UserPromptSubmit")
    (let ((rexel-kill-buffer-action 'keep)
          (first-transcript (herald--transcript-buffer first))
          (second-transcript (herald--transcript-buffer second))
          picked
          seen-kill-action)
      (unwind-protect
          (progn
            (with-current-buffer first
              (add-hook 'kill-buffer-hook
                        (lambda () (setq seen-kill-action rexel-kill-buffer-action))
                        nil t))
            (cl-letf (((symbol-function 'herald--read-agent-buffer)
                       (lambda (_prompt) (setq picked t) third))
                      ((symbol-function 'yes-or-no-p) (lambda (_) t)))
              ;; In an agent buffer, kills that agent and its transcript without picking.
              (with-current-buffer first
                (call-interactively #'herald-kill))
              (should-not picked)
              (should-not (buffer-live-p first))
              (should-not (buffer-live-p first-transcript))
              (should (eq seen-kill-action 'close))
              ;; In a transcript buffer, kills its source agent and the transcript.
              (with-current-buffer second-transcript
                (call-interactively #'herald-kill))
              (should-not picked)
              (should-not (buffer-live-p second))
              (should-not (buffer-live-p second-transcript))
              ;; Outside an agent buffer, prompts to pick an agent to kill.
              (with-temp-buffer
                (call-interactively #'herald-kill))
              (should picked)
              (should-not (buffer-live-p third))))
        (when (buffer-live-p first-transcript)
          (kill-buffer first-transcript))
        (when (buffer-live-p second-transcript)
          (kill-buffer second-transcript))))))

(ert-deftest herald-test-board-shows-terminal-title ()
  (herald-test-with-terminal terminal
    (herald-test-report "block:1" 'hook_event_name "UserPromptSubmit" 'cwd "/tmp")
    (with-current-buffer terminal
      (setq-local ghostel-title "✳ Fix login bug"))
    (save-window-excursion
      (herald)
      (should (string-match-p "working.*herald-test.*/tmp.*Fix login bug"
                              (buffer-string)))
      (should-not (string-match-p "✳" (buffer-string))))
    (kill-buffer herald-buffer-name)))

(ert-deftest herald-test-board-without-title ()
  (herald-test-with-terminal _terminal
    (herald-test-report "block:1" 'hook_event_name "SessionStart" 'cwd "/tmp")
    (should (equal (herald--agent-title (gethash "block:1" herald--agents)) ""))))

(ert-deftest herald-test-annotation-shows-status ()
  (herald-test-with-terminal terminal
    (herald-test-report "block:1" 'hook_event_name "UserPromptSubmit" 'cwd "/tmp")
    (with-current-buffer terminal
      (should (eq ghostel-annotation-function #'herald--annotation))
      (should (equal (funcall ghostel-annotation-function) "working"))
      (cl-letf (((symbol-function 'rexel--annotation) (lambda () "disconnected")))
        (should (equal (funcall ghostel-annotation-function)
                       "working (disconnected)"))))))

(ert-deftest herald-test-switch-to-agent-reads-agents ()
  (herald-test-with-terminal terminal
    (herald-test-report "block:1" 'hook_event_name "Stop" 'cwd "/tmp/project")
    (with-current-buffer terminal
      (setq-local ghostel-title "✳ Fix login bug"))
    (let (seen-default seen-annotation)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt collection &rest args)
                   (let* ((name (buffer-name terminal))
                          (metadata (funcall collection "" nil 'metadata)))
                     (setq seen-default (nth 4 args)
                           seen-annotation
                           (funcall (alist-get 'annotation-function (cdr metadata))
                                    name))
                     name))))
        (save-window-excursion
          (with-temp-buffer
            (call-interactively #'herald-switch-to-agent)
            (should (eq (window-buffer) terminal)))))
      (should (equal seen-default (buffer-name terminal)))
      (should (string-match-p "done.*Fix login bug.*/tmp/project" seen-annotation)))))

(ert-deftest herald-test-board-cannot-be-spoofed ()
  (herald-test-with-terminal terminal
    (herald-test-report "block:1" 'hook_event_name "Notification"
                            'notification_type "permission_prompt"
                            'message "Approve?\n done  *claude: bank*  fake\u202eevil"
                            'cwd "/tmp/a\nb")
    (herald-test-report "block:1" 'model_name "Opus\r\e[2J")
    (with-current-buffer terminal
      (setq-local ghostel-title "✳ Title\nfake row\u2066"))
    (with-current-buffer (herald--board)
      ;; One agent, one row, with no control or direction characters.
      (should (= (count-lines (point-min) (point-max)) 1))
      (should-not (string-match-p "[\u0000-\u0009\u000b-\u001f\u202e\u2066]"
                                  (buffer-string)))
      ;; The line break became a space.
      (should (string-match-p "Approve\\?  done" (buffer-string))))
    ;; Fields of the wrong type are dropped, not shown or fatal.
    (herald-test-report "block:1" 'hook_event_name "UserPromptSubmit" 'cwd 42)
    (herald-test-report "block:1" 'model_name 7)
    (let ((agent (gethash "block:1" herald--agents)))
      (should-not (herald-agent-cwd agent))
      (should-not (herald-agent-model agent)))
    (herald--board)
    (kill-buffer herald-buffer-name)))

(ert-deftest herald-test-reads-only-regular-files ()
  ;; A repository could make its settings a pipe or a link to a device.
  (should-not (herald--read-json-file "/dev/zero"))
  (should-not (herald--read-json-file "/nonexistent/settings.json"))
  (let* ((dir (make-temp-file "herald-big" t))
         (big (expand-file-name "big.json" dir))
         (link (expand-file-name "link.json" dir)))
    (unwind-protect
        (progn
          (with-temp-file big
            (insert "{\"statusLine\":{\"command\":\"x\"}}"))
          (make-symbolic-link big link)
          (should (herald--read-json-file big))
          (should (herald--read-json-file link))
          (with-temp-file big
            (insert "{\"a\":\"" (make-string (* 1024 1024) ?x) "\"}"))
          (should-not (herald--read-json-file big))
          ;; A symlink to an oversized file must not bypass the size limit.
          (should-not (herald--read-json-file link)))
      (delete-directory dir t)))
  (herald-test-with-terminal terminal
    (herald-test-report "block:1" 'hook_event_name "SessionStart"
                            'transcript_path "/dev/zero")
    (should-error (herald--transcript-file terminal) :type 'user-error)))

(ert-deftest herald-test-report-skips-noop-refresh-and-keeps-cwd ()
  (herald-test-with-terminal terminal
    (let ((refreshes 0)
          (herald--lighter ""))
      (cl-letf* ((orig (symbol-function 'herald--refresh))
                 ((symbol-function 'herald--refresh)
                  (lambda () (cl-incf refreshes) (funcall orig))))
        (herald-test-report "block:1" 'hook_event_name "UserPromptSubmit"
                                'cwd "/tmp/project")
        (should (= refreshes 1))
        ;; Repeat event with no state change skips redrawing, and keeps cwd when omitted.
        (should (eq (herald-test-report "block:1" 'hook_event_name "PostToolUse") t))
        (should (= refreshes 1))
        (should (equal (herald-agent-cwd (gethash "block:1" herald--agents))
                       "/tmp/project"))
        ;; Changing the blocked message refreshes even when status stays blocked.
        (herald-test-report "block:1" 'hook_event_name "Notification"
                                'notification_type "permission_prompt" 'message "First")
        (should (= refreshes 2))
        (should (equal herald--lighter " [1 blocked]"))
        (herald-test-report "block:1" 'hook_event_name "Notification"
                                'notification_type "permission_prompt" 'message "Second")
        (should (= refreshes 3))
        (should (equal (herald-agent-message (gethash "block:1" herald--agents))
                       "Second"))
        ;; Killing an untracked block buffer does not refresh.
        (with-temp-buffer
          (setq herald-test--block-id "block:999")
          (herald--forget-current-buffer))
        (should (= refreshes 3))
        ;; Killing the tracked buffer clears the cached lighter.
        (with-current-buffer terminal
          (herald--forget-current-buffer))
        (should (= refreshes 4))
        (should (equal herald--lighter ""))))))

(ert-deftest herald-test-board-highlights-line ()
  (herald-test-with-terminal _terminal
    (herald-test-report "block:1" 'hook_event_name "UserPromptSubmit")
    (save-window-excursion
      (herald)
      (should hl-line-mode)
      (should (overlay-start hl-line-overlay)))
    (kill-buffer herald-buffer-name)))

(ert-deftest herald-test-switch-to-agent-without-agents ()
  (let ((herald--agents (make-hash-table :test #'equal)))
    (should-error (herald--read-agent-buffer "Agent") :type 'user-error)))

(ert-deftest herald-test-report-records-context ()
  (herald-test-with-terminal _terminal
    (should-not (herald-test-report "block:1" 'hook_event_name "Info"
                                        'context_tokens 100))
    (herald-test-report "block:1" 'hook_event_name "UserPromptSubmit" 'cwd "/tmp")
    (should (eq (herald-test-report "block:1" 'hook_event_name "Info"
                                        'context_tokens 52400 'context_percent 26.2)
                t))
    (let ((agent (gethash "block:1" herald--agents)))
      (should (= (herald-agent-context-tokens agent) 52400))
      (should (equal (herald--format-context agent) "52k 26%"))
      (should (eq (herald-test-status "block:1") 'working))
      (herald-test-report "block:1" 'hook_event_name "Info"
                              'context_tokens :null 'context_percent :null)
      (should (equal (herald--format-context agent) ""))
      (herald-test-report "block:1" 'hook_event_name "Info" 'context_tokens 812)
      (should (equal (herald--format-context agent) "812"))
      (herald-test-report "block:1" 'hook_event_name "Stop")
      (should (equal (herald--format-context agent) "812"))
      (herald-test-report "block:1" 'hook_event_name "SessionStart")
      (should (equal (herald--format-context agent) "")))))

(ert-deftest herald-test-interrupt-leaves-agent-idle ()
  (herald-test-with-terminal _terminal
    (herald-test-report "block:1" 'hook_event_name "UserPromptSubmit")
    (herald-test-report "block:1" 'hook_event_name "Interrupt")
    (should (eq (herald-test-status "block:1") 'idle))))

(defun herald-test-type (buffer key &optional command)
  "Note KEY, sent by COMMAND, as typed into BUFFER."
  (with-current-buffer buffer
    (let ((last-command-event key)
          (this-command command))
      (herald--note-input))))

(ert-deftest herald-test-answering-prompt-clears-blocked ()
  (herald-test-with-terminal terminal
    (herald-test-report "block:1" 'hook_event_name "Notification"
                            'notification_type "permission_prompt"
                            'message "Claude needs your permission to use Bash")
    (herald-test-type terminal ?1)
    (should (eq (herald-test-status "block:1") 'working))
    (should-not (herald-agent-message (gethash "block:1" herald--agents)))
    (herald-test-type terminal ?x)
    (should (eq (herald-test-status "block:1") 'working))))

(ert-deftest herald-test-interrupt-key-leaves-agent-idle ()
  (herald-test-with-terminal terminal
    (herald-test-report "block:1" 'hook_event_name "UserPromptSubmit")
    (herald-test-type terminal 'escape)
    (should (eq (herald-test-status "block:1") 'idle))
    (herald-test-report "block:1" 'hook_event_name "Notification"
                            'notification_type "permission_prompt")
    (herald-test-type terminal ?\C-c 'ghostel-send-C-c)
    (should (eq (herald-test-status "block:1") 'idle))))

(ert-deftest herald-test-input-leaves-done-alone ()
  (herald-test-with-terminal terminal
    (herald-test-report "block:1" 'hook_event_name "Stop")
    (herald-test-type terminal 'escape)
    (should (eq (herald-test-status "block:1") 'done))))

(ert-deftest herald-test-board-refresh-timer ()
  (let ((herald--refresh-timer nil)
        (herald-buffer-name "*herald-timer-test*"))
    (unwind-protect
        (progn
          (with-current-buffer (get-buffer-create herald-buffer-name)
            (herald-list-mode))
          (should (timerp herald--refresh-timer))
          (let ((timer herald--refresh-timer))
            (with-current-buffer herald-buffer-name
              (herald-list-mode))
            (should (eq herald--refresh-timer timer)))
          (kill-buffer herald-buffer-name)
          (herald--refresh-tick)
          (should-not herald--refresh-timer))
      (herald--stop-refresh-timer)
      (when (get-buffer herald-buffer-name)
        (kill-buffer herald-buffer-name)))))

(ert-deftest herald-test-board-refresh-timer-disabled ()
  (let ((herald--refresh-timer nil)
        (herald-refresh-interval nil))
    (with-temp-buffer
      (herald-list-mode)
      (should-not herald--refresh-timer))))

(defun herald-test-dead-pid ()
  "Return the process ID of a process that has exited."
  (let ((process (start-process "herald-test" nil "true")))
    (while (process-live-p process)
      (accept-process-output process 0.05))
    (process-id process)))

(ert-deftest herald-test-ignores-agents-the-agent-runs ()
  (herald-test-with-terminal _terminal
    (herald-test-report "block:1" 'hook_event_name "UserPromptSubmit"
                            'pid (emacs-pid))
    ;; A `claude -p' the agent runs reports under the same REX_BLOCK.
    (should-not (herald-test-report "block:1" 'hook_event_name "SessionStart"
                                        'pid 1 'model_name "Haiku"))
    (herald-test-report "block:1" 'hook_event_name "SessionEnd" 'pid 1)
    (should (eq (herald-test-status "block:1") 'working))
    (should-not (herald-agent-model (gethash "block:1" herald--agents)))
    (herald-test-report "block:1" 'hook_event_name "Stop" 'pid (emacs-pid))
    (should (eq (herald-test-status "block:1") 'done))))

(ert-deftest herald-test-new-process-takes-over-after-exit ()
  (herald-test-with-terminal _terminal
    (herald-test-report "block:1" 'hook_event_name "UserPromptSubmit"
                            'pid (herald-test-dead-pid))
    ;; The agent died without a SessionEnd, and a new one started.
    (herald-test-report "block:1" 'hook_event_name "SessionStart" 'pid (emacs-pid))
    (should (eq (herald-test-status "block:1") 'idle))
    (should (eql (herald-agent-pid (gethash "block:1" herald--agents))
                 (emacs-pid)))))

(ert-deftest herald-test-clear-keeps-agent ()
  ;; /clear's SessionEnd may reach Emacs after its SessionStart.
  (herald-test-with-terminal _terminal
    (herald-test-report "block:1" 'hook_event_name "SessionStart")
    (herald-test-report "block:1" 'hook_event_name "SessionEnd" 'reason "clear")
    (should (eq (herald-test-status "block:1") 'idle))))

(ert-deftest herald-test-report-records-model ()
  (herald-test-with-terminal _terminal
    (herald-test-report "block:1" 'hook_event_name "SessionStart")
    (should (eq (herald-test-report "block:1" 'hook_event_name "Info"
                                        'model_name "Opus 5.5")
                t))
    (let ((agent (gethash "block:1" herald--agents)))
      (should (equal (herald-agent-model agent) "Opus 5.5"))
      ;; Other events, and Claude Code's own model field, leave it alone.
      (herald-test-report "block:1" 'hook_event_name "SessionStart"
                              'model "claude-opus-5-5")
      (should (equal (herald-agent-model agent) "Opus 5.5"))
      (herald-test-report "block:1" 'hook_event_name "Info" 'model_name :null)
      (should-not (herald-agent-model agent)))))

(ert-deftest herald-test-board-shows-context ()
  (herald-test-with-terminal _terminal
    (herald-test-report "block:1" 'hook_event_name "UserPromptSubmit" 'cwd "/tmp")
    (herald-test-report "block:1" 'hook_event_name "Info" 'model_name "Sonnet 5.5"
                            'context_tokens 1250000 'context_percent 62.5)
    (save-window-excursion
      (herald)
      (should (string-match-p "working.*herald-test.*Sonnet 5\\.5.*1\\.2M 62%.*/tmp"
                              (buffer-string))))
    (kill-buffer herald-buffer-name)))

(ert-deftest herald-test-format-tokens ()
  (should (equal (herald--format-tokens 0) "0"))
  (should (equal (herald--format-tokens 999) "999"))
  (should (equal (herald--format-tokens 52400) "52k"))
  (should (equal (herald--format-tokens 999400) "999k"))
  (should (equal (herald--format-tokens 999600) "1.0M")))

(ert-deftest herald-test-format-age ()
  (should (equal (herald--format-age 5) "5s"))
  (should (equal (herald--format-age 125) "2m"))
  (should (equal (herald--format-age 7300) "2h"))
  (should (equal (herald--format-age 200000) "2d")))

(defun herald-test-run-hook (env input &rest args)
  "Run the hook script with ENV, stdin INPUT and ARGS.
Return its exit code and the form it passed to emacsclient."
  (let* ((dir (make-temp-file "herald" t))
         (capture (expand-file-name "eval" dir))
         (client (expand-file-name "emacsclient" dir))
         (coding-system-for-read 'utf-8)
         (coding-system-for-write 'utf-8))
    (unwind-protect
        (progn
          (with-temp-file client
            (insert "#!/bin/sh\nprintf '%s' \"$2\" > " (shell-quote-argument capture) "\n"))
          (set-file-modes client #o755)
          (let* ((process-environment
                  (append (list (concat "HERALD_EMACSCLIENT=" client)
                                "HERALD_TRANSPORT=emacsclient")
                          env process-environment))
                 (code (with-temp-buffer
                         (insert input)
                         (apply #'call-process-region (point-min) (point-max)
                                herald-test-hook nil nil nil args))))
            (list code
                  (when (file-exists-p capture)
                    (with-temp-buffer
                      (insert-file-contents capture)
                      (car (read-from-string (buffer-string))))))))
      (delete-directory dir t))))

(ert-deftest herald-test-hook-quotes-event-for-emacs ()
  (let* ((message "Say \"hi\" to C:\\path\nnext line ünïcode 🎉 \e[0m")
         (input (json-serialize `((hook_event_name . "Notification")
                                  (message . ,message)
                                  (cwd . "/tmp/project")
                                  (tool_response . ,(make-string 300000 ?x)))))
         (result (herald-test-run-hook '("REX_BLOCK=block:01a10d99-7") input))
         (form (nth 1 result))
         (event (json-parse-string (nth 2 form) :object-type 'alist :null-object nil)))
    (should (= (car result) 0))
    (should (eq (nth 0 form) 'herald-report))
    (should (equal (nth 1 form) "block:01a10d99-7"))
    (should (equal (alist-get 'message event) message))
    (should (equal (alist-get 'cwd event) "/tmp/project"))
    (should-not (alist-get 'tool_response event))))

(ert-deftest herald-test-hook-passes-context ()
  (let* ((input "{\"hook_event_name\":\"Info\",\"model_name\":\"Opus\",\"model\":\"x\",\"context_tokens\":5,\"context_percent\":null}")
         (form (nth 1 (herald-test-run-hook '("REX_BLOCK=block:1") input)))
         (event (json-parse-string (nth 2 form) :object-type 'alist :null-object :null)))
    (should (equal (alist-get 'model_name event) "Opus"))
    (should-not (assq 'model event))
    (should (equal (alist-get 'context_tokens event) 5))
    (should (eq (alist-get 'context_percent event) :null))))

(ert-deftest herald-test-send-falls-back-to-rex-action ()
  (let* ((dir (make-temp-file "herald-fallback" t))
         (capture (expand-file-name "rex-args" dir))
         (fake-rex (expand-file-name "rex" dir))
         (coding-system-for-read 'utf-8)
         (coding-system-for-write 'utf-8))
    (unwind-protect
        (progn
          (with-temp-file fake-rex
            (insert "#!/bin/sh\nprintf '%s\\n' \"$@\" > "
                    (shell-quote-argument capture) "\necho true\n"))
          (set-file-modes fake-rex #o755)
          (let ((process-environment
                 (append (list "REX_BLOCK=block:abc-123"
                               "HERALD_EMACSCLIENT=false"
                               (concat "HERALD_BIN=" fake-rex)
                               "HERALD_CLIENT=emacs")
                         process-environment)))
            (with-temp-buffer
              (insert "{\"hook_event_name\":\"Stop\",\"cwd\":\"/srv/app\"}")
              (should (= (call-process-region (point-min) (point-max)
                                              herald-test-hook t t nil)
                         0))
              (should (equal (buffer-string) ""))))
          (let* ((lines (with-temp-buffer
                          (insert-file-contents capture)
                          (split-string (buffer-string) "\n" t)))
                 (args-idx (seq-position lines "--args"))
                 (payload (json-parse-string (nth (1+ args-idx) lines)
                                             :object-type 'alist :null-object nil)))
            (should (equal (seq-take lines 6)
                           '("-C" "emacs" "do" "herald.report" "-b" "block:abc-123")))
            (should (equal (alist-get 'id payload) "block:abc-123"))
            (should (equal (alist-get 'hook_event_name (alist-get 'event payload)) "Stop"))
            (should (equal (alist-get 'cwd (alist-get 'event payload)) "/srv/app"))))
      (delete-directory dir t))))

(defun herald-test-run-statusline (env input &rest args)
  "Run the status line script twice with ENV, stdin INPUT and ARGS.
Return the output of each run and the forms passed to emacsclient."
  (let* ((dir (make-temp-file "herald" t))
         (capture (expand-file-name "eval" dir))
         (client (expand-file-name "emacsclient" dir))
         (coding-system-for-read 'utf-8)
         (coding-system-for-write 'utf-8))
    (unwind-protect
        (progn
          (with-temp-file client
            (insert "#!/bin/sh\nprintf '%s\\n' \"$2\" >> " (shell-quote-argument capture)
                    "\necho t\n"))
          (set-file-modes client #o755)
          (let ((process-environment
                 (append env
                         (list (concat "HERALD_EMACSCLIENT=" client)
                               "HERALD_TRANSPORT=emacsclient"
                               (concat "XDG_RUNTIME_DIR=" dir)
                               (concat "XDG_CACHE_HOME=" dir))
                         process-environment)))
            (append
             (cl-loop repeat 2
                      collect (with-temp-buffer
                                (insert input)
                                (apply #'call-process-region (point-min) (point-max)
                                       herald-test-statusline t t nil args)
                                (buffer-string)))
             (list (when (file-exists-p capture)
                     (with-temp-buffer
                       (insert-file-contents capture)
                       (let (forms)
                         (condition-case nil
                             (while t (push (read (current-buffer)) forms))
                           (end-of-file))
                         (nreverse forms))))))))
      (delete-directory dir t))))

(defconst herald-test-statusline-input
  (json-serialize
   '((session_id . "abc")
     (model . ((display_name . "Opus")))
     (context_window . ((context_window_size . 200000)
                        (used_percentage . 26)
                        (current_usage . ((input_tokens . 4)
                                          (output_tokens . 500)
                                          (cache_creation_input_tokens . 600)
                                          (cache_read_input_tokens . 51396))))))))

(ert-deftest herald-test-statusline-reports-context-once ()
  (pcase-let ((`(,first ,second ,forms)
               (herald-test-run-statusline '("REX_BLOCK=block:3")
                                               herald-test-statusline-input
                                               "jq -r .model.display_name")))
    (should (equal first "Opus\n"))
    (should (equal second "Opus\n"))
    (should (= (length forms) 1))
    (should (equal (nth 1 (car forms)) "block:3"))
    (let ((event (json-parse-string (nth 2 (car forms)) :object-type 'alist)))
      (should (equal (alist-get 'hook_event_name event) "Info"))
      (should (equal (alist-get 'model_name event) "Opus"))
      (should (equal (alist-get 'context_tokens event) 52000))
      (should (equal (alist-get 'context_percent event) 26)))))

(ert-deftest herald-test-statusline-cache-without-runtime-dir ()
  ;; With no XDG_RUNTIME_DIR the cache goes in XDG_CACHE_HOME, never a
  ;; shared directory such as /tmp, and still stops repeat reports.
  (pcase-let ((`(,_ ,_ ,forms)
               (herald-test-run-statusline
                '("REX_BLOCK=block:3" "XDG_RUNTIME_DIR" "TMPDIR=/nonexistent")
                herald-test-statusline-input)))
    (should (= (length forms) 1))))

(ert-deftest herald-test-statusline-unknown-context ()
  (pcase-let ((`(,_ ,_ ,forms)
               (herald-test-run-statusline
                '("REX_BLOCK=block:3")
                "{\"session_id\":\"abc\",\"context_window\":{\"used_percentage\":7,\"current_usage\":null}}")))
    (let ((event (json-parse-string (nth 2 (car forms)) :object-type 'alist
                                    :null-object :null)))
      (should (eq (alist-get 'context_tokens event) :null))
      (should (eq (alist-get 'context_percent event) :null)))))

(ert-deftest herald-test-statusline-outside-rex ()
  (pcase-let ((`(,first ,_ ,forms)
               (herald-test-run-statusline '("REX_BLOCK")
                                               herald-test-statusline-input
                                               "echo plain")))
    (should (equal first "plain\n"))
    (should-not forms)))

(ert-deftest herald-test-statusline-caches-rex-true-reply ()
  (let* ((dir (make-temp-file "herald-sl-rex" t))
         (count-file (expand-file-name "calls" dir))
         (fake-rex (expand-file-name "rex" dir)))
    (unwind-protect
        (progn
          (with-temp-file fake-rex
            (insert "#!/bin/sh\necho x >> " (shell-quote-argument count-file) "\necho true\n"))
          (set-file-modes fake-rex #o755)
          (let ((process-environment
                 (append (list "REX_BLOCK=block:remote-1"
                               "HERALD_TRANSPORT=rex"
                               (concat "HERALD_BIN=" fake-rex)
                               (concat "XDG_RUNTIME_DIR=" dir)
                               (concat "XDG_CACHE_HOME=" dir))
                         process-environment)))
            (dotimes (_ 2)
              (with-temp-buffer
                (insert herald-test-statusline-input)
                (call-process-region (point-min) (point-max)
                                     herald-test-statusline nil nil nil))))
          (should (= (with-temp-buffer
                       (insert-file-contents count-file)
                       (count-lines (point-min) (point-max)))
                     1)))
      (delete-directory dir t))))

(ert-deftest herald-test-mode-manages-rexel-action ()
  (let ((defined nil)
        (removed nil)
        (herald-start-server nil))
    (cl-letf (((symbol-function 'rexel-define-action)
               (lambda (name fn &rest props) (setq defined (list name fn props))))
              ((symbol-function 'rexel-remove-action)
               (lambda (name) (setq removed name))))
      (unwind-protect
          (progn
            (herald-mode 1)
            (should (equal (car defined) "herald.report"))
            (should (eq (cadr defined) #'herald--action-report))
            (herald-mode -1)
            (should (equal removed "herald.report")))
        (when herald-mode
          (herald-mode -1))))))

(ert-deftest herald-test-hook-passes-pid-and-reason ()
  (let* ((input "{\"hook_event_name\":\"SessionEnd\",\"reason\":\"clear\"}")
         (form (nth 1 (herald-test-run-hook '("REX_BLOCK=block:1" "CLAUDE_PID=4242")
                                                input)))
         (event (json-parse-string (nth 2 form) :object-type 'alist)))
    (should (equal (alist-get 'reason event) "clear"))
    (should (equal (alist-get 'pid event) 4242)))
  ;; Pi sends its own pid, which wins over an inherited CLAUDE_PID.
  (let* ((input "{\"hook_event_name\":\"Stop\",\"pid\":7}")
         (form (nth 1 (herald-test-run-hook '("REX_BLOCK=block:1" "CLAUDE_PID=4242")
                                                input))))
    (should (equal (alist-get 'pid (json-parse-string (nth 2 form) :object-type 'alist)) 7)))
  (let* ((form (nth 1 (herald-test-run-hook '("REX_BLOCK=block:1" "CLAUDE_PID")
                                                "{\"hook_event_name\":\"Stop\"}"))))
    (should (eq (alist-get 'pid (json-parse-string (nth 2 form) :object-type 'alist
                                                   :null-object :null))
                :null))))

(ert-deftest herald-test-hook-skips-untracked-terminals ()
  (dolist (env '(("REX_BLOCK") ("REX_BLOCK=") ("REX_BLOCK=block:1;rm")
                 ("REX_BLOCK=../evil")))
    (let ((result (herald-test-run-hook env "{\"hook_event_name\":\"Stop\"}")))
      (should (= (car result) 0))
      (should-not (nth 1 result)))))

(ert-deftest herald-test-hook-prints-nothing ()
  ;; Claude Code adds the output of some hooks to the conversation.
  (let ((process-environment (append '("REX_BLOCK=block:1"
                                       "HERALD_EMACSCLIENT=echo"
                                       "HERALD_TRANSPORT=emacsclient")
                                     process-environment)))
    (with-temp-buffer
      (insert "{\"hook_event_name\":\"SessionStart\"}")
      (should (= (call-process-region (point-min) (point-max)
                                      herald-test-hook t t nil)
                 0))
      (should (equal (buffer-string) "")))))

(ert-deftest herald-test-hook-ignores-emacsclient-failure ()
  (let ((process-environment (append '("REX_BLOCK=block:1"
                                       "HERALD_EMACSCLIENT=false"
                                       "HERALD_TRANSPORT=emacsclient")
                                     process-environment)))
    (should (= (with-temp-buffer
                 (insert "{\"hook_event_name\":\"Stop\"}")
                 (call-process-region (point-min) (point-max)
                                      herald-test-hook nil nil nil))
               0))))

;; Launching agents via rexel

(defmacro herald-test-with-fake-rexel (state &rest body)
  "Run BODY with rexel stubbed out, recording RPCs and buffers in STATE.
STATE is bound to a plist with `:requests', `:sessions', `:buffers',
`:next-block', `:started', and `:defer-show' (when non-nil, `rexel-show-block'
records a thunk in `:pending-show' instead of creating the buffer right away)."
  (declare (indent 1))
  `(let ((,state (list :requests nil :sessions nil :buffers nil
                       :next-block 0 :started nil :connected '(nil)
                       :known '(nil) :defer-show nil :pending-show nil))
         (herald--agents (make-hash-table :test #'equal))
         (herald--pending-launches (make-hash-table :test #'equal))
         (herald-notify-function #'ignore))
     (unwind-protect
         (cl-letf (((symbol-function 'rexel-connected-hosts)
                    (lambda () (plist-get ,state :connected)))
                   ((symbol-function 'rexel-known-hosts)
                    (lambda () (plist-get ,state :known)))
                   ((symbol-function 'rexel-start-server)
                    (lambda ()
                      (plist-put ,state :started t)
                      (plist-put ,state :known (cons nil (plist-get ,state :known)))))
                   ((symbol-function 'rexel-connect)
                    (lambda (host &optional callback)
                      (plist-put ,state :connected (cons host (plist-get ,state :connected)))
                      (when callback (funcall callback))))
                   ((symbol-function 'rexel-block-id)
                    (lambda (&optional buffer)
                      (let ((b (or buffer (current-buffer))))
                        (and (buffer-live-p b)
                             (buffer-local-value 'herald-test--block-id b)))))
                   ((symbol-function 'rexel-block-p)
                    (lambda (&optional buffer) (and (rexel-block-id buffer) t)))
                   ((symbol-function 'rexel-block-buffer)
                    (lambda (id)
                      (seq-find (lambda (b)
                                  (and (buffer-live-p b)
                                       (equal (buffer-local-value 'herald-test--block-id b) id)))
                                (buffer-list))))
                   ((symbol-function 'rexel-host) (lambda (&optional _b) nil))
                   ((symbol-function 'rexel--annotation) (lambda () nil))
                   ((symbol-function 'rexel-request)
                    (lambda (target method &optional payload callback)
                      (plist-put ,state :requests
                                 (append (plist-get ,state :requests)
                                         (list (list target method payload))))
                      (pcase method
                        ("session.list"
                         (when callback
                           (funcall callback
                                    `((sessions . ,(vconcat (plist-get ,state :sessions))))
                                    nil)))
                        ("session.create"
                         (let* ((n (1+ (plist-get ,state :next-block)))
                                (sid (format "session:%d" n))
                                (bid (format "block:%d" n))
                                (label (or (alist-get 'label payload) (format "auto-%d" n))))
                           (plist-put ,state :next-block n)
                           (plist-put ,state :sessions
                                      (append (plist-get ,state :sessions)
                                              (list `((session_id . ,sid) (label . ,label)))))
                           (when callback
                             (funcall callback
                                      `((session_id . ,sid)
                                        (initial_windows
                                         . [((window_id . ,(format "win:%d" n))
                                             (block_ids . ,(vector bid)))]))
                                      nil))))
                        ("session.new_window"
                         (let* ((n (1+ (plist-get ,state :next-block)))
                                (bid (format "block:%d" n)))
                           (plist-put ,state :next-block n)
                           (when callback
                             (funcall callback
                                      `((window_id . ,(format "win:%d" n))
                                        (block_ids . ,(vector bid)))
                                      nil)))))))
                   ((symbol-function 'rexel-show-block)
                    (lambda (_host _sid bid &optional action)
                      (let ((open
                             (lambda ()
                               (let ((buf (generate-new-buffer (format "*rex:%s*" bid))))
                                 (with-current-buffer buf
                                   (setq herald-test--block-id bid)
                                   (setq-local ghostel-buffer-name-function #'ignore)
                                   (herald--on-block-open))
                                 (plist-put ,state :buffers
                                            (append (plist-get ,state :buffers) (list buf)))
                                 (pop-to-buffer buf action)
                                 buf))))
                        (if (plist-get ,state :defer-show)
                            (plist-put ,state :pending-show open)
                          (funcall open))))))
           ,@body)
       (dolist (buf (plist-get ,state :buffers))
         (when (buffer-live-p buf)
           (kill-buffer buf))))))

(ert-deftest herald-test-launch-creates-project-session-then-tabs ()
  (let ((herald-agent-commands '(("claude" "claude" "--verbose")
                                     ("pi" "pi")))
        (herald-load-integrations nil))
    (herald-test-with-fake-rexel state
      (herald-launch "claude" "/tmp/project")
      (let* ((buf1 (car (plist-get state :buffers)))
             (create (nth 1 (plist-get state :requests)))
             (win (aref (alist-get 'initial_windows (nth 2 create)) 0))
             (block (alist-get 'block (alist-get 'layout win)))
             (opts (alist-get 'options block)))
        (should (equal (buffer-name buf1) "*claude: project*"))
        (should (equal (nth 1 create) "session.create"))
        (should (equal (alist-get 'label (nth 2 create)) "project"))
        (should (equal (alist-get 'window_label win) "claude"))
        (should (equal (alist-get 'flavor block) "com.superlogical.terminal.shell"))
        (should (equal (alist-get 'cwd opts) "/tmp/project"))
        (should (equal (alist-get 'command opts) ["claude" "--verbose"]))
        (should (eq (alist-get 'interactive opts) t))
        (with-current-buffer buf1
          (should-not ghostel-buffer-name-function)
          (should (equal herald--launch-directory "/tmp/project/"))))
      ;; Second launch in the same project opens a tab in the existing session.
      (herald-launch "pi" "/tmp/project" "tests")
      (let* ((buf2 (nth 1 (plist-get state :buffers)))
             (new-win (car (last (plist-get state :requests))))
             (payload (nth 2 new-win))
             (opts (alist-get 'options (alist-get 'block (alist-get 'layout payload)))))
        (should (equal (buffer-name buf2) "*pi: project (tests)*"))
        (should (equal (nth 1 new-win) "session.new_window"))
        (should (equal (alist-get 'session_id payload) "session:1"))
        (should (equal (alist-get 'window_label payload) "pi (tests)"))
        (should (equal (alist-get 'command opts) ["pi"]))))))

(ert-deftest herald-test-launch-respects-rexel-environment-and-autostart ()
  (let ((herald-agent-commands '(("pi" "pi")))
        (herald-load-integrations nil)
        (herald-session-function nil)
        (rexel-environment '("REX_CLIENT=emacs" "UNSET_ME"))
        (rexel-autostart-server t))
    (herald-test-with-fake-rexel state
      (plist-put state :connected nil)
      (plist-put state :known nil)
      (herald-launch "pi" "/tmp/project")
      (should (plist-get state :started))
      (let* ((create (car (plist-get state :requests)))
             (win (aref (alist-get 'initial_windows (nth 2 create)) 0))
             (env (alist-get 'env (alist-get 'options (alist-get 'block (alist-get 'layout win))))))
        (should (equal (nth 1 create) "session.create"))
        (should-not (assq 'label (nth 2 create)))
        (should (equal (alist-get 'REX_CLIENT env) "emacs"))
        (should (eq (alist-get 'UNSET_ME env) :null))))))

(ert-deftest herald-test-launch-respects-interactive-shell ()
  (let ((herald-interactive-shell t))
    (let* ((layout (herald--block-layout '("pi") "/tmp/project"))
           (opts (alist-get 'options (alist-get 'block layout))))
      (should (eq (alist-get 'interactive opts) t))))
  (let ((herald-interactive-shell nil))
    (let* ((layout (herald--block-layout '("pi") "/tmp/project"))
           (opts (alist-get 'options (alist-get 'block layout))))
      (should-not (assq 'interactive opts)))))

(ert-deftest herald-test-launch-buffers-early-events ()
  (let ((herald-agent-commands '(("pi" "pi")))
        (herald-load-integrations nil))
    (herald-test-with-fake-rexel state
      (plist-put state :defer-show t)
      (herald-launch "pi" "/tmp/project")
      ;; SessionStart and UserPromptSubmit arrive before the block buffer opens.
      (should (eq (herald-test-report "block:1" 'hook_event_name "SessionStart"
                                          'cwd "/tmp/project" 'transcript_path "/tmp/s.jsonl")
                  t))
      (should (eq (herald-test-report "block:1" 'hook_event_name "UserPromptSubmit")
                  t))
      (should (= (hash-table-count herald--agents) 0))
      ;; Once rexel opens the block buffer, early events replay in order.
      (let ((buf (funcall (plist-get state :pending-show))))
        (should (equal (buffer-name buf) "*pi: project*"))
        (should (eq (herald-test-status "block:1") 'working))
        (let ((agent (gethash "block:1" herald--agents)))
          (should (eq (herald-agent-buffer agent) buf))
          (should (equal (herald-agent-cwd agent) "/tmp/project"))
          (should (equal (herald-agent-transcript agent) "/tmp/s.jsonl")))))))

;; C-c a a from the control screen's board.
(ert-deftest herald-test-launch-from-control-board-uses-window-below ()
  (let ((herald-agent-commands '(("pi" "pi")))
        (herald-load-integrations nil))
    (herald-test-with-fake-rexel state
      (save-window-excursion
        (delete-other-windows)
        (herald-control)
        (let* ((board (selected-window))
               (below (window-parameter board 'herald-control)))
          (herald-launch "pi" "/tmp/project")
          (let ((buffer (car (plist-get state :buffers))))
            (should (eq (window-buffer board) (get-buffer herald-buffer-name)))
            (should (eq (window-buffer below) buffer))
            (should (eq (selected-window) below))
            (herald-control-quit)))))
    (kill-buffer herald-buffer-name)))

(ert-deftest herald-test-board-launches-in-line-project ()
  (let ((herald-agent-commands '(("pi" "pi")))
        (herald-load-integrations nil))
    (herald-test-with-fake-rexel state
      (let ((terminal (generate-new-buffer "*herald-existing*")))
        (unwind-protect
            (progn
              (with-current-buffer terminal
                (setq herald-test--block-id "block:99"
                      herald--launch-directory "/tmp/line-project/"
                      default-directory "/tmp/worktree/"))
              (herald-test-report "block:99" 'hook_event_name "UserPromptSubmit"
                                      'cwd "/tmp/worktree")
              (cl-letf (((symbol-function 'herald--read-agent) (lambda () "pi"))
                        ((symbol-function 'read-string) (lambda (&rest _) ""))
                        ((symbol-function 'project-current) (lambda (&rest _) nil))
                        ((symbol-function 'project-prompt-project-dir)
                         (lambda () default-directory)))
                (save-window-excursion
                  (delete-other-windows)
                  (switch-to-buffer terminal)
                  (herald-control)
                  (let ((below (window-parameter nil 'herald-control)))
                    (herald-list-launch)
                    (let* ((create (nth 1 (plist-get state :requests)))
                           (win (aref (alist-get 'initial_windows (nth 2 create)) 0))
                           (cwd (alist-get 'cwd (alist-get 'options
                                                           (alist-get 'block (alist-get 'layout win))))))
                      (should (eq (selected-window) below))
                      ;; Uses launch directory, not the worktree cwd.
                      (should (equal cwd "/tmp/line-project")))
                    (herald-control-quit)))))
          (kill-buffer terminal)
          (when (get-buffer herald-buffer-name)
            (kill-buffer herald-buffer-name)))))))

(ert-deftest herald-test-launch-names-buffer ()
  (let ((herald-agent-commands '(("pi" "pi")))
        (herald-load-integrations nil))
    (herald-test-with-fake-rexel state
      (herald-launch "pi" "/tmp/project/")
      (herald-launch "pi" "/tmp/project")
      (herald-launch "pi" "/tmp/project" " tests ")
      (herald-launch "pi" "/tmp/project" "")
      (pcase-let ((`(,first ,second ,named ,blank) (plist-get state :buffers)))
        (should (equal (buffer-name first) "*pi: project*"))
        (should (equal (buffer-name second) "*pi: project*<2>"))
        (should (equal (buffer-name named) "*pi: project (tests)*"))
        (should (equal (buffer-name blank) "*pi: project*<3>"))
        (with-current-buffer first
          (should-not ghostel-buffer-name-function))))))

(ert-deftest herald-test-launch-reads-name-with-two-prefixes ()
  (let ((herald-agent-commands '(("pi" "pi")))
        (herald-load-integrations nil)
        (herald-launch-ask-name nil)
        chose-project)
    (herald-test-with-fake-rexel state
      (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "pi"))
                ((symbol-function 'read-string) (lambda (&rest _) "tests"))
                ((symbol-function 'herald--launch-directory)
                 (lambda (choose) (setq chose-project choose) "/tmp/project")))
        (let ((current-prefix-arg '(16)))
          (call-interactively #'herald-launch)
          (should (equal (buffer-name (car (plist-get state :buffers)))
                         "*pi: project (tests)*"))
          (should-not chose-project))))))

(ert-deftest herald-test-launch-asks-name-when-configured ()
  (let ((herald-agent-commands '(("pi" "pi")))
        (herald-load-integrations nil)
        (answer "tests")
        asked)
    (herald-test-with-fake-rexel state
      (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "pi"))
                ((symbol-function 'read-string)
                 (lambda (&rest _) (setq asked t) answer))
                ((symbol-function 'herald--launch-directory)
                 (lambda (_choose) "/tmp/project")))
        (let ((current-prefix-arg nil)
              (herald-launch-ask-name nil))
          (call-interactively #'herald-launch)
          (should-not asked))
        (let ((current-prefix-arg nil)
              (herald-launch-ask-name t))
          (call-interactively #'herald-launch)
          (should asked)
          (should (equal (buffer-name (nth 1 (plist-get state :buffers)))
                         "*pi: project (tests)*")))))))

(ert-deftest herald-test-launch-uses-default-agent ()
  (let ((herald-agent-commands '(("claude" "claude")
                                 ("pi" "pi")))
        (herald-load-integrations nil)
        (herald-launch-ask-name nil)
        asked-agent
        asked-dir)
    (herald-test-with-fake-rexel state
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) (setq asked-agent t) "pi"))
                ((symbol-function 'herald--launch-directory)
                 (lambda (_choose) (setq asked-dir t) "/tmp/project")))
        (let ((herald-default-agent "claude"))
          (call-interactively #'herald-launch)
          (should-not asked-agent)
          (should asked-dir)
          (should (equal (buffer-name (car (plist-get state :buffers)))
                         "*claude: project*")))
        (let ((herald-default-agent nil))
          (setq asked-agent nil)
          (call-interactively #'herald-launch)
          (should asked-agent)
          (should (equal (buffer-name (nth 1 (plist-get state :buffers)))
                         "*pi: project*")))
        (let ((herald-default-agent "nope"))
          (setq asked-agent nil
                asked-dir nil)
          (should-error (call-interactively #'herald-launch) :type 'user-error)
          (should-not asked-agent)
          (should-not asked-dir))))))

(ert-deftest herald-test-launch-rejects-unknown-agent ()
  (let ((herald-agent-commands '(("claude" "claude"))))
    (herald-test-with-fake-rexel state
      (should-error (herald-launch "nope" "/tmp/") :type 'user-error)
      (should-not (plist-get state :requests)))))

(ert-deftest herald-test-launch-directory ()
  (cl-letf (((symbol-function 'project-current) (lambda (&rest _) '(transient . "/src/here/")))
            ((symbol-function 'project-prompt-project-dir) (lambda (&rest _) "/src/chosen/")))
    (should (equal (herald--launch-directory) "/src/here/"))
    (should (equal (herald--launch-directory t) "/src/chosen/")))
  (cl-letf (((symbol-function 'project-current) #'ignore)
            ((symbol-function 'project-prompt-project-dir) (lambda (&rest _) "/src/chosen/")))
    (should (equal (herald--launch-directory) "/src/chosen/"))))

(ert-deftest herald-test-launch-loads-integrations ()
  (let ((herald-agent-commands '(("claude" "claude" "--verbose")
                                     ("pi" "/usr/bin/pi")))
        (herald-load-integrations t))
    (herald-test-with-fake-rexel state
      (herald-launch "claude" "/tmp/project")
      (herald-launch "pi" "/tmp/project")
      (let* ((reqs (plist-get state :requests))
             (create (nth 1 reqs))
             (claude-cmd (append (alist-get 'command
                                            (alist-get 'options
                                                       (alist-get 'block
                                                                  (alist-get 'layout
                                                                             (aref (alist-get 'initial_windows (nth 2 create)) 0)))))
                                 nil))
             (new-win (nth 3 reqs))
             (pi-cmd (append (alist-get 'command
                                        (alist-get 'options
                                                   (alist-get 'block
                                                              (alist-get 'layout (nth 2 new-win)))))
                             nil)))
        (should (equal (seq-take claude-cmd 4)
                       (list "claude" "--plugin-dir"
                             (directory-file-name herald--root) "--settings")))
        (should (equal (car (last claude-cmd)) "--verbose"))
        (should (equal pi-cmd
                       (list "/usr/bin/pi" "-e"
                             (expand-file-name "pi/herald.ts" herald--root))))))))

(defmacro herald-test-with-claude-settings (user &rest body)
  "Run BODY with `project' bound to a fresh project directory.
The user's Claude settings hold the JSON string USER, unless it is nil."
  (declare (indent 1))
  (let ((root (make-symbol "root")))
    `(let* ((,root (make-temp-file "herald" t))
            (process-environment
             (cons (concat "CLAUDE_CONFIG_DIR=" (expand-file-name "config" ,root))
                   process-environment)))
       (unwind-protect
           (progn
             (make-directory (expand-file-name "config" ,root))
             (make-directory (expand-file-name "project/.claude" ,root) t)
             (when ,user
               (with-temp-file (expand-file-name "config/settings.json" ,root)
                 (insert ,user)))
             (let ((project (expand-file-name "project/" ,root)))
               ,@body))
         (delete-directory ,root t)))))

(defun herald-test-statusline-setting (directory)
  "Return the statusLine `herald--claude-settings' makes for DIRECTORY."
  (alist-get 'statusLine
             (json-parse-string (herald--claude-settings directory)
                                :object-type 'alist :false-object :false)))

(ert-deftest herald-test-claude-settings-without-statusline ()
  (herald-test-with-claude-settings nil
    (let ((statusline (herald-test-statusline-setting project)))
      (should (equal (alist-get 'type statusline) "command"))
      (should (equal (alist-get 'command statusline)
                     (shell-quote-argument
                      (expand-file-name "bin/herald-statusline" herald--root)))))))

(ert-deftest herald-test-claude-settings-wraps-user-statusline ()
  (herald-test-with-claude-settings
      "{\"statusLine\":{\"type\":\"command\",\"command\":\"~/bin/line 'a b'\",\"padding\":2,\"hideVimModeIndicator\":false}}"
    (let ((statusline (herald-test-statusline-setting project)))
      (should (equal (alist-get 'padding statusline) 2))
      (should (eq (alist-get 'hideVimModeIndicator statusline) :false))
      (should (string-suffix-p (concat " " (shell-quote-argument "~/bin/line 'a b'"))
                               (alist-get 'command statusline))))
    ;; Project settings win over the user's.
    (with-temp-file (expand-file-name ".claude/settings.json" project)
      (insert "{\"statusLine\":{\"type\":\"command\",\"command\":\"project-line\"}}"))
    (should (string-suffix-p " project-line"
                             (alist-get 'command (herald-test-statusline-setting project))))))

(ert-deftest herald-test-claude-statusline-can-be-disabled ()
  (let ((herald-claude-statusline nil))
    (should (equal (herald--integration-args "claude" "/tmp/")
                   (list "--plugin-dir" (directory-file-name herald--root))))))

(ert-deftest herald-test-integration-args-skip-other-programs ()
  (should-not (herald--integration-args "aider")))

(ert-deftest herald-test-integration-files-exist ()
  (should (file-exists-p (expand-file-name "hooks/hooks.json" herald--root)))
  (should (file-executable-p (expand-file-name "bin/herald-send" herald--root)))
  (should (file-executable-p (expand-file-name "bin/herald-hook" herald--root)))
  (should (file-executable-p (expand-file-name "bin/herald-statusline" herald--root))))

(ert-deftest herald-test-remote-path-prefix ()
  (herald-test-with-terminal terminal
    (with-current-buffer terminal
      (setq default-directory "/ssh:studio:/srv/app/"))
    (herald-test-report "block:1" 'hook_event_name "UserPromptSubmit" 'cwd "/srv/work")
    (let ((agent (gethash "block:1" herald--agents)))
      (should (equal (herald--agent-directory agent) "/ssh:studio:/srv/work"))
      (should (equal (herald--remote-path terminal "/ssh:studio:/srv/work")
                     "/ssh:studio:/srv/work"))
      (should-not (herald--foreign-p agent `((pid . 1)))))))

;;; Transcripts

(ert-deftest herald-test-hook-passes-transcript-path ()
  (let* ((input "{\"hook_event_name\":\"Stop\",\"transcript_path\":\"/tmp/s.jsonl\"}")
         (form (nth 1 (herald-test-run-hook '("REX_BLOCK=block:1") input))))
    (should (equal (alist-get 'transcript_path
                              (json-parse-string (nth 2 form) :object-type 'alist))
                   "/tmp/s.jsonl"))))

(ert-deftest herald-test-report-records-transcript ()
  (herald-test-with-terminal _terminal
    (herald-test-report "block:1" 'hook_event_name "SessionStart"
                            'transcript_path "/tmp/a.jsonl")
    (let ((agent (gethash "block:1" herald--agents)))
      (should (equal (herald-agent-transcript agent) "/tmp/a.jsonl"))
      ;; Events without a path, such as Pi's, keep the one recorded.
      (herald-test-report "block:1" 'hook_event_name "Stop"
                              'transcript_path :null)
      (should (equal (herald-agent-transcript agent) "/tmp/a.jsonl"))
      ;; /clear starts a new session file.
      (herald-test-report "block:1" 'hook_event_name "SessionStart"
                              'transcript_path "/tmp/b.jsonl")
      (should (equal (herald-agent-transcript agent) "/tmp/b.jsonl")))))

(defconst herald-test-transcript-lines
  '(((type . "permission-mode") (permissionMode . "default"))
    ((type . "user") (isMeta . t) (message (role . "user") (content . "Caveat: ignore")))
    ((type . "user") (message (role . "user")
                              (content . "<command-name>/model</command-name>")))
    ((type . "user") (message (role . "user") (content . "Fix the bug")))
    ((type . "assistant") (message (role . "assistant")
                                   (content . [((type . "thinking") (thinking . "hmm"))])))
    ((type . "assistant") (message (role . "assistant")
                                   (content . [((type . "text") (text . "Looking."))])))
    ((type . "assistant") (message (role . "assistant")
                                   (content . [((type . "tool_use") (name . "Bash")
                                                (input (command . "make test\nmore")
                                                       (description . "Run tests")))])))
    ((type . "assistant") (message (role . "assistant")
                                   (content . [((type . "tool_use") (name . "Grep")
                                                (input (pattern . "a`b")))])))
    ((type . "user") (message (role . "user")
                              (content . [((type . "tool_result") (content . "ok"))])))
    ((type . "assistant") (isSidechain . t)
     (message (role . "assistant") (content . [((type . "text") (text . "subagent"))])))
    ((type . "assistant") (message (role . "assistant")
                                   (content . [((type . "text") (text . "Fixed it."))])))
    ((type . "user") (message (role . "user")
                              (content . [((type . "text") (text . "Next"))])))
    ((type . "user") (message (role . "user")
                              (content . [((type . "text")
                                           (text . "[Request interrupted by user]"))]))))
  "A Claude Code transcript, one JSON object per element.")

(defmacro herald-test-with-transcript (file &rest body)
  "Run BODY with FILE bound to a transcript file of the test lines.
It ends with a half-written line, as a file being appended to may."
  (declare (indent 1))
  `(let ((,file (make-temp-file "herald-transcript" nil ".jsonl")))
     (unwind-protect
         (progn
           (with-temp-file ,file
             (dolist (line herald-test-transcript-lines)
               (insert (json-serialize line) "\n"))
             (insert "{\"type\":\"assistant\",\"message\":{"))
           ,@body)
       (delete-file ,file))))

(defconst herald-test-transcript-markdown
  "# You

Fix the bug

## Claude

Looking.

- `Bash: make test`
- `` Grep: a`b ``

Fixed it.

# You

Next

*Interrupted*

"
  "The Markdown for `herald-test-transcript-lines'.")

(defun herald-test-transcript-markdown (file)
  "Return the Markdown herald makes of transcript FILE."
  (with-temp-buffer
    (let ((transcript (herald--transcript file)))
      (herald--insert-transcript (car transcript) (cdr transcript)))
    (buffer-string)))

(ert-deftest herald-test-transcript-renders-markdown ()
  (herald-test-with-transcript file
    (should (equal (herald-test-transcript-markdown file)
                   herald-test-transcript-markdown))))

(defconst herald-test-pi-session-lines
  '(((type . "session") (version . 3) (id . "uuid") (cwd . "/tmp/project"))
    ((type . "message") (id . "s1") (parentId . :null)
     (message (role . "system") (content . "") (sections (preamble . "You are"))))
    ((type . "model_change") (id . "m1") (parentId . "s1") (modelId . "x"))
    ((type . "message") (id . "u1") (parentId . "m1")
     (message (role . "user") (content . "Fix the bug")))
    ((type . "message") (id . "a1") (parentId . "u1")
     (message (role . "assistant") (stopReason . "toolUse")
              (content . [((type . "thinking") (thinking . "hmm"))
                          ((type . "text") (text . "Looking."))
                          ((type . "toolCall") (id . "c1") (name . "bash")
                           (arguments (command . "make test")))
                          ((type . "toolCall") (id . "c2") (name . "read")
                           (arguments (path . "herald.el")))])))
    ((type . "message") (id . "r1") (parentId . "a1")
     (message (role . "toolResult") (toolCallId . "c1") (toolName . "bash")
              (content . [((type . "text") (text . "ok"))])))
    ;; A branch you left with /tree.
    ((type . "message") (id . "u2") (parentId . "r1")
     (message (role . "user") (content . "Abandoned idea")))
    ((type . "message") (id . "a2") (parentId . "u2")
     (message (role . "assistant") (stopReason . "stop")
              (content . [((type . "text") (text . "Not shown."))])))
    ;; The branch you are on, continuing from r1.
    ((type . "message") (id . "a3") (parentId . "r1")
     (message (role . "assistant") (stopReason . "stop")
              (content . [((type . "text") (text . "Fixed it."))])))
    ((type . "message") (id . "u3") (parentId . "a3")
     (message (role . "user") (content . [((type . "text") (text . "Next"))])))
    ((type . "message") (id . "a4") (parentId . "u3")
     (message (role . "assistant") (stopReason . "aborted") (content . [])))
    ((type . "message") (id . "u4") (parentId . "a4")
     (message (role . "user") (content . "Again")))
    ((type . "message") (id . "a5") (parentId . "u4")
     (message (role . "assistant") (stopReason . "error")
              (errorMessage . "rate limited") (content . []))))
  "A Pi session, one JSON object per element.")

(ert-deftest herald-test-pi-transcript-renders-markdown ()
  (let ((file (make-temp-file "herald-pi" nil ".jsonl")))
    (unwind-protect
        (progn
          (with-temp-file file
            (dolist (line herald-test-pi-session-lines)
              (insert (json-serialize line) "\n")))
          (should (equal (herald-test-transcript-markdown file)
                         "# You

Fix the bug

## Pi

Looking.

- `bash: make test`
- `read: herald.el`

Fixed it.

# You

Next

*Interrupted*

# You

Again

*Error: rate limited*

")))
      (delete-file file))))

(ert-deftest herald-test-board-shows-transcript-below ()
  (herald-test-with-transcript file
    (herald-test-with-terminal terminal
      (let ((herald-transcript-major-mode 'text-mode))
        (herald-test-report "block:1" 'hook_event_name "SessionStart"
                                'transcript_path file)
        (save-window-excursion
          (delete-other-windows)
          (switch-to-buffer terminal)
          (herald-control)
          (let ((board (selected-window))
                (below (window-parameter nil 'herald-control)))
            (herald-list-transcript)
            (unwind-protect
                (progn
                  (should (eq (selected-window) below))
                  (should (equal (buffer-name (window-buffer below))
                                 "*herald-test transcript*"))
                  (should (eq (current-buffer) (window-buffer below)))
                  (should (= (window-point below) (point-max)))
                  (should (eq (window-buffer board) (get-buffer herald-buffer-name)))
                  ;; Toggling goes back to the agent, still below.
                  (herald-transcript-toggle)
                  (should (eq (window-buffer below) terminal)))
              (kill-buffer "*herald-test transcript*")
              (herald-control-quit))))))
    (kill-buffer herald-buffer-name)))

(ert-deftest herald-test-transcript-toggle ()
  (herald-test-with-transcript file
    (herald-test-with-terminal terminal
      (let ((herald-transcript-major-mode 'text-mode)
            (transcript nil))
        (herald-test-report "block:1" 'hook_event_name "SessionStart"
                                'transcript_path file)
        (switch-to-buffer terminal)
        (unwind-protect
            (progn
              (herald-transcript-toggle)
              (setq transcript (current-buffer))
              (should (equal (buffer-name) "*herald-test transcript*"))
              (should (eq (window-buffer) transcript))
              (should (equal (buffer-string) herald-test-transcript-markdown))
              (should (eobp))
              (should buffer-read-only)
              ;; g rereads and keeps point.
              (goto-char (point-min))
              (with-temp-buffer
                (insert-file-contents file)
                (goto-char (point-max))
                (insert "}}\n" (json-serialize '((type . "user")
                                                  (message (content . "Again")))) "\n")
                (write-region nil nil file))
              (herald-transcript-refresh)
              (should (bobp))
              (should (string-suffix-p "# You\n\nAgain\n\n" (buffer-string)))
              ;; Toggling again goes back to the agent.
              (herald-transcript-toggle)
              (should (eq (window-buffer) terminal)))
          (when (buffer-live-p transcript)
            (kill-buffer transcript)))))))

(defmacro herald-test-with-prompt (terminal prompt &rest body)
  "Run BODY as if Ctrl+G in agent buffer TERMINAL opened buffer PROMPT.
Runs the server hooks herald uses, in the order emacsclient would."
  (declare (indent 2))
  (let ((file (make-symbol "file")))
    `(herald-test-with-transcript ,file
       (herald-test-with-terminal ,terminal
         (let ((herald-transcript-major-mode 'text-mode)
               (herald-transcript-with-prompt t)
               (,prompt (generate-new-buffer "claude-prompt-abc.md")))
           (herald-test-report "block:1" 'hook_event_name "SessionStart"
                                   'transcript_path ,file)
           (delete-other-windows)
           (switch-to-buffer ,terminal)
           (unwind-protect
               (progn
                 (with-current-buffer ,prompt
                   (setq buffer-file-name "/tmp/claude-prompt-abc.md")
                   (herald--note-prompt-source))
                 (switch-to-buffer ,prompt)
                 (herald--prompt-opened)
                 ,@body)
             (with-current-buffer ,prompt
               (setq buffer-file-name nil))
             (kill-buffer ,prompt)
             (when-let* ((transcript (get-buffer "*herald-test transcript*")))
               (kill-buffer transcript))
             (delete-other-windows)))))))

(defun herald-test-transcript-window ()
  "Return the window above the selected one if it shows a transcript."
  (when-let* ((window (window-in-direction 'above)))
    (and (buffer-local-value 'herald-transcript-mode (window-buffer window))
         window)))

(ert-deftest herald-test-transcript-caches-unchanged-file ()
  (herald-test-with-transcript file
    (herald-test-with-terminal terminal
      (let ((herald-transcript-major-mode 'text-mode)
            (parses 0)
            (transcript nil))
        (herald-test-report "block:1" 'hook_event_name "SessionStart"
                                'transcript_path file)
        (unwind-protect
            (cl-letf* ((orig (symbol-function 'herald--transcript))
                       ((symbol-function 'herald--transcript)
                        (lambda (path) (cl-incf parses) (funcall orig path))))
              (setq transcript (herald--open-transcript terminal))
              (should (= parses 1))
              ;; Opening again with an unchanged file reuses the buffer contents.
              (should (eq (herald--open-transcript terminal) transcript))
              (should (= parses 1))
              ;; Explicit refresh always rereads.
              (with-current-buffer transcript
                (herald-transcript-refresh))
              (should (= parses 2))
              ;; Appending to the file invalidates the cache.
              (with-temp-buffer
                (insert-file-contents file)
                (goto-char (point-max))
                (insert "}}\n" (json-serialize '((type . "user")
                                                  (message (content . "Updated")))) "\n")
                (write-region nil nil file))
              (herald--open-transcript terminal)
              (should (= parses 3))
              (with-current-buffer transcript
                (should (string-suffix-p "# You\n\nUpdated\n\n" (buffer-string)))))
          (when (buffer-live-p transcript)
            (kill-buffer transcript)))))))

(ert-deftest herald-test-transcript-handles-malformed-lines-and-nil-text ()
  (let ((file (make-temp-file "herald-malformed" nil ".jsonl")))
    (unwind-protect
        (progn
          (with-temp-file file
            ;; Broken line matching the regexp followed by a valid line whose
            ;; content mentions the regexp twice, plus a nil text block.
            (insert "{\"type\":\"user\",\"broken\n"
                    (json-serialize '((type . "user")
                                      (message (content . [((type . "text") (text . :null))
                                                           ((type . "text")
                                                            (text . "\"type\":\"user\" ok"))]))))
                    "\n"))
          (should (equal (herald-test-transcript-markdown file)
                         "# You\n\n\"type\":\"user\" ok\n\n")))
      (delete-file file))))

(ert-deftest herald-test-prompt-shows-transcript ()
  (herald-test-with-prompt terminal prompt
    (should (eq (window-buffer) prompt))
    (let ((window (herald-test-transcript-window)))
      (should window)
      (should (= (window-point window)
                 (with-current-buffer (window-buffer window) (point-max)))))
    ;; The toggle hides and shows it.
    (with-current-buffer prompt
      (herald-transcript-toggle)
      (should-not (herald-test-transcript-window))
      (should (one-window-p))
      (herald-transcript-toggle)
      (should (herald-test-transcript-window)))
    ;; Finishing the prompt closes it.
    (with-current-buffer prompt
      (herald--prompt-done))
    (should (one-window-p))
    (should (eq (window-buffer) prompt))
    ;; If the transcript window was switched to another buffer, one toggle
    ;; reopens the transcript and hiding clears `herald-beside-prompt'.
    (let ((other (generate-new-buffer "*herald-other*")))
      (unwind-protect
          (with-current-buffer prompt
            (herald-transcript-toggle)
            (set-window-buffer (herald-test-transcript-window) other)
            (herald-transcript-toggle)
            (let ((window (herald-test-transcript-window)))
              (should window)
              (should (window-parameter window 'herald-beside-prompt))
              (herald--prompt-done)
              (should-not (and (window-live-p window)
                               (window-parameter window 'herald-beside-prompt)))))
        (kill-buffer other)))))

(ert-deftest herald-test-prompt-transcript-quits-with-q ()
  (herald-test-with-prompt terminal prompt
    (select-window (herald-test-transcript-window))
    (herald-transcript-toggle)
    (should (one-window-p))
    (should (eq (window-buffer) prompt))))

(ert-deftest herald-test-prompt-transcript-can-be-off ()
  (let ((herald-transcript-with-prompt nil)
        (herald-transcript-major-mode 'text-mode))
    (herald-test-with-transcript file
      (herald-test-with-terminal terminal
        (herald-test-report "block:1" 'hook_event_name "SessionStart"
                                'transcript_path file)
        (delete-other-windows)
        (switch-to-buffer terminal)
        (let ((prompt (generate-new-buffer "claude-prompt-abc.md")))
          (unwind-protect
              (with-current-buffer prompt
                (setq buffer-file-name "/tmp/claude-prompt-abc.md")
                (herald--note-prompt-source)
                (should (eq herald--prompt-source terminal))
                (switch-to-buffer prompt)
                (herald--prompt-opened)
                (should (one-window-p))
                ;; The toggle still shows it.
                (herald-transcript-toggle)
                (should (herald-test-transcript-window))
                (herald--prompt-done)
                (should (one-window-p))
                (setq buffer-file-name nil))
            (kill-buffer prompt)
            (when-let* ((transcript (get-buffer "*herald-test transcript*")))
              (kill-buffer transcript))))))))

(ert-deftest herald-test-prompt-ignores-other-files ()
  (herald-test-with-terminal terminal
    (herald-test-report "block:1" 'hook_event_name "SessionStart")
    (switch-to-buffer terminal)
    (dolist (name '("/tmp/notes.md" "/tmp/prompt.md" "/tmp/claude-prompt-abc.md"
                    "/tmp/pi-editor-x1/prompt.md"))
      (with-temp-buffer
        (setq buffer-file-name name)
        ;; Only a prompt file opened from an agent's window counts.
        (herald--note-prompt-source)
        (should (eq (and herald--prompt-source t)
                    (and (member name '("/tmp/claude-prompt-abc.md"
                                        "/tmp/pi-editor-x1/prompt.md"))
                         t)))
        (setq buffer-file-name nil))))
  (with-temp-buffer
    (setq buffer-file-name "/tmp/claude-prompt-abc.md")
    (save-window-excursion
      (switch-to-buffer (get-buffer-create "*not an agent*"))
      (herald--note-prompt-source))
    (should-not herald--prompt-source)
    (setq buffer-file-name nil)
    (kill-buffer "*not an agent*")))

(ert-deftest herald-test-transcript-toggle-errors ()
  (with-temp-buffer
    (should-error (herald-transcript-toggle) :type 'user-error))
  (herald-test-with-terminal terminal
    (herald-test-report "block:1" 'hook_event_name "SessionStart")
    (with-current-buffer terminal
      (should-error (herald-transcript-toggle) :type 'user-error))))

;;; Antigravity CLI

(defun herald-test-agy (id state &rest fields)
  "Report an Antigravity status line event in STATE, with FIELDS, for ID."
  (apply #'herald-test-report id 'hook_event_name "AgyState" 'agent_state state
         fields))

(ert-deftest herald-test-agy-tracks-lifecycle ()
  (herald-test-with-terminal terminal
    (herald-test-agy "block:1" "authenticating" 'cwd "/tmp/project")
    (should (eq (herald-test-status "block:1") 'idle))
    (should (eq (herald-agent-buffer (gethash "block:1" herald--agents)) terminal))
    ;; Starting up and sitting idle are not a finished turn.
    (herald-test-agy "block:1" "idle")
    (should (eq (herald-test-status "block:1") 'idle))
    (herald-test-agy "block:1" "working")
    (should (eq (herald-test-status "block:1") 'working))
    (herald-test-agy "block:1" "tool_use" 'tool_confirmation_pending t
                         'message "Waiting for tool approval")
    (should (eq (herald-test-status "block:1") 'blocked))
    (should (equal (herald-agent-message (gethash "block:1" herald--agents))
                   "Waiting for tool approval"))
    (herald-test-agy "block:1" "tool_use")
    (should (eq (herald-test-status "block:1") 'working))
    (should-not (herald-agent-message (gethash "block:1" herald--agents)))
    (herald-test-agy "block:1" "idle")
    (should (eq (herald-test-status "block:1") 'done))
    ;; Still idle on the next report: no new turn has finished.
    (herald--set-status (gethash "block:1" herald--agents) 'idle)
    (herald-test-agy "block:1" "idle")
    (should (eq (herald-test-status "block:1") 'idle))
    (herald-test-agy "block:1" "working")
    (herald-test-agy "block:1" "error")
    (should (eq (herald-test-status "block:1") 'done))))

(ert-deftest herald-test-report-answers-t-when-recorded ()
  ;; The status line caches only reports Emacs answers t to, so a report
  ;; that changes nothing must still answer t, or it is sent again on
  ;; every redraw.
  (herald-test-with-terminal _terminal
    (should-not (herald-test-report "block:1" 'hook_event_name "Info" 'model_name "G"))
    (should (eq (herald-test-agy "block:1" "idle" 'model_name "G") t))
    (should (eq (herald-test-agy "block:1" "idle" 'model_name "G") t))
    (should (eq (herald-test-report "block:1" 'hook_event_name "Info" 'model_name "G") t))
    (should-not (herald-test-report "block:2" 'hook_event_name "SessionStart"))))

(ert-deftest herald-test-agy-prompt ()
  (should (equal (herald--agy-prompt
                  "<USER_REQUEST>\nFix it\n</USER_REQUEST>\n<USER_SETTINGS_CHANGE>x</USER_SETTINGS_CHANGE>")
                 "Fix it"))
  (should (equal (herald--agy-prompt "plain") "plain"))
  (should-not (herald--agy-prompt "<USER_REQUEST>\n\n</USER_REQUEST>"))
  ;; A long prompt must not overflow the regexp matcher.
  (let ((long (make-string 200000 ?x)))
    (should (equal (herald--agy-prompt (concat "<USER_REQUEST>\n" long "\n</USER_REQUEST>"))
                   long))))

(ert-deftest herald-test-agy-interrupt-stays-idle ()
  (herald-test-with-terminal terminal
    (herald-test-agy "block:1" "working")
    (with-current-buffer terminal
      (let ((last-command-event 'escape))
        (herald--note-input)))
    (should (eq (herald-test-status "block:1") 'idle))
    (herald-test-agy "block:1" "idle")
    (should (eq (herald-test-status "block:1") 'idle))))

(ert-deftest herald-test-agy-title ()
  (herald-test-with-terminal terminal
    (herald-test-agy "block:1" "idle" 'title :null)
    (let ((agent (gethash "block:1" herald--agents)))
      (should (equal (herald--agent-title agent) ""))
      (herald-test-agy "block:1" "working" 'title "Fix\nlogin")
      (should (equal (herald--agent-title agent) "Fix login"))
      ;; A terminal title wins.
      (with-current-buffer terminal
        (setq-local ghostel-title "Other"))
      (should (equal (herald--agent-title agent) "Other")))))

(ert-deftest herald-test-statusline-reports-agy-state ()
  (let ((input (json-serialize
                '((product . "antigravity")
                  (session_id . "e12a")
                  (cwd . "/tmp/project")
                  (agent_state . "tool_use")
                  (tool_confirmation_pending . t)
                  (conversation_title . "Fix login")
                  (transcript_path . "/tmp/t.jsonl")
                  (model . ((id . "Gemini") (display_name . "Gemini")))
                  (context_window . ((used_percentage . 1.5)
                                     (current_usage . ((input_tokens . 2000)
                                                       (cache_read_input_tokens . 8000)))))))))
    (pcase-let ((`(,_ ,_ ,forms)
                 (herald-test-run-statusline '("REX_BLOCK=block:3") input)))
      (should (= (length forms) 1))
      (let ((event (json-parse-string (nth 2 (car forms)) :object-type 'alist)))
        (should (equal (alist-get 'hook_event_name event) "AgyState"))
        (should (equal (alist-get 'agent_state event) "tool_use"))
        (should (eq (alist-get 'tool_confirmation_pending event) t))
        (should (equal (alist-get 'message event) "Waiting for tool approval"))
        (should (equal (alist-get 'title event) "Fix login"))
        (should (equal (alist-get 'cwd event) "/tmp/project"))
        (should (equal (alist-get 'transcript_path event) "/tmp/t.jsonl"))
        (should (equal (alist-get 'model_name event) "Gemini"))
        (should (equal (alist-get 'context_tokens event) 10000))
        (should (integerp (alist-get 'pid event)))))))

(defmacro herald-test-with-agy-settings (user &rest body)
  "Run BODY with HOME holding Antigravity settings with JSON string USER.
No settings file when USER is nil."
  (declare (indent 1))
  (let ((home (make-symbol "home")))
    `(let* ((,home (make-temp-file "herald" t))
            (process-environment (cons (concat "HOME=" ,home) process-environment)))
       (unwind-protect
           (progn
             (when ,user
               (make-directory (expand-file-name ".gemini/antigravity-cli" ,home) t)
               (with-temp-file (expand-file-name ".gemini/antigravity-cli/settings.json"
                                                 ,home)
                 (insert ,user)))
             ,@body)
         (delete-directory ,home t)))))

(defun herald-test-agy-statusline ()
  "Return the statusLine `herald--integration-args' gives agy."
  (let ((args (herald--integration-args "/opt/bin/agy" "/tmp/")))
    (should (equal (car args) "--settings"))
    (alist-get 'statusLine (json-parse-string (nth 1 args) :object-type 'alist
                                              :false-object :false))))

(ert-deftest herald-test-agy-settings-without-statusline ()
  (herald-test-with-agy-settings nil
    (let ((statusline (herald-test-agy-statusline)))
      (should (equal (alist-get 'command statusline)
                     (shell-quote-argument
                      (expand-file-name "bin/herald-statusline" herald--root))))
      ;; Keep the CLI's own status line, with herald's empty one below.
      (should (eq (alist-get 'stack_with_default statusline) t)))))

(ert-deftest herald-test-agy-settings-wrap-user-statusline ()
  (herald-test-with-agy-settings
      "{\"statusLine\":{\"type\":\"command\",\"command\":\"~/line.sh\",\"padding\":1}}"
    (let ((statusline (herald-test-agy-statusline)))
      (should (string-suffix-p (concat " " (shell-quote-argument "~/line.sh"))
                               (alist-get 'command statusline)))
      (should (equal (alist-get 'padding statusline) 1))
      (should-not (assq 'stack_with_default statusline)))))

(defconst herald-test-agy-transcript-lines
  '(((step_index . 0) (source . "USER_EXPLICIT") (type . "USER_INPUT") (status . "DONE")
     (content . "<USER_REQUEST>\nFix the bug\n</USER_REQUEST>\n<ADDITIONAL_METADATA>\nThe time.\n</ADDITIONAL_METADATA>"))
    ((step_index . 1) (source . "MODEL") (type . "PLANNER_RESPONSE") (status . "DONE")
     (thinking . "Hmm")
     (content . "Looking.")
     (tool_calls . [((name . "run_command")
                     (args . ((CommandLine . "\"make test\"")
                              (WaitMsBeforeAsync . "5000"))))
                    ((name . "view_file")
                     (args . ((AbsolutePath . "\"/src/herald.el\""))))]))
    ((step_index . 2) (source . "MODEL") (type . "GENERIC") (status . "DONE")
     (content . "Command exited with code 0."))
    ((step_index . 3) (source . "MODEL") (type . "PLANNER_RESPONSE") (status . "DONE")
     (content . "Fixed it."))
    ((step_index . 4) (source . "USER_EXPLICIT") (type . "USER_INPUT") (status . "DONE")
     (content . "<USER_REQUEST>\nNext\n</USER_REQUEST>"))
    ((step_index . 5) (source . "MODEL") (type . "PLANNER_RESPONSE") (status . "CANCELED")
     (content . ""))))

(ert-deftest herald-test-agy-transcript-renders-markdown ()
  (let ((file (make-temp-file "herald-agy" nil ".jsonl")))
    (unwind-protect
        (progn
          (with-temp-file file
            (dolist (line herald-test-agy-transcript-lines)
              (insert (json-serialize line) "\n")))
          (should (equal (herald-test-transcript-markdown file)
                         "# You

Fix the bug

## Antigravity

Looking.

- `run_command: make test`
- `view_file: /src/herald.el`

Fixed it.

# You

Next

*Interrupted*

")))
      (delete-file file))))

(ert-deftest herald-test-agy-transcript-path ()
  (let* ((home (make-temp-file "herald" t))
         (app (expand-file-name ".gemini/antigravity/brain/c1/t.jsonl" home))
         (cli (expand-file-name ".gemini/antigravity-cli/brain/c1/t.jsonl" home)))
    (unwind-protect
        (progn
          ;; Neither exists yet: keep the path as reported.
          (should (equal (herald--agy-transcript-path app) app))
          (make-directory (file-name-directory cli) t)
          (write-region "" nil cli)
          (should (equal (herald--agy-transcript-path app) cli))
          ;; Antigravity 2.0's own transcripts are where it says.
          (make-directory (file-name-directory app) t)
          (write-region "" nil app)
          (should (equal (herald--agy-transcript-path app) app))
          (should-not (herald--agy-transcript-path nil))
          (should (equal (herald--agy-transcript-path "/tmp/x.jsonl") "/tmp/x.jsonl")))
      (delete-directory home t))))

(ert-deftest herald-test-agy-prompt-file ()
  (should (string-match-p herald--prompt-file-regexp
                          "/var/folders/x/T/antigravity-prompt-4061847.txt"))
  (should (string-match-p herald--prompt-file-regexp
                          "/var/folders/x/T/jetski-prompt-1174663245.txt"))
  (should-not (string-match-p herald--prompt-file-regexp
                              "/tmp/antigravity-prompt-1/notes.md"))
  (should-not (string-match-p herald--prompt-file-regexp "/tmp/jetski-prompt-1/notes.md")))

;;; Codex

(ert-deftest herald-test-codex-tracks-lifecycle ()
  (herald-test-with-terminal terminal
    (herald-test-report "block:1" 'hook_event_name "SessionStart" 'cwd "/tmp/project")
    (should (eq (herald-test-status "block:1") 'idle))
    (herald-test-report "block:1" 'hook_event_name "UserPromptSubmit" 'cwd "/tmp/project")
    (should (eq (herald-test-status "block:1") 'working))
    (herald-test-report "block:1" 'hook_event_name "PermissionRequest" 'cwd "/tmp/project"
                            'message "Approve git push")
    (should (eq (herald-test-status "block:1") 'blocked))
    (should (equal (herald-agent-message (gethash "block:1" herald--agents))
                   "Approve git push"))
    (herald-test-report "block:1" 'hook_event_name "PostToolUse" 'cwd "/tmp/project")
    (should (eq (herald-test-status "block:1") 'working))
    ;; Only the context use: the status stays.
    (herald-test-report "block:1" 'hook_event_name "PostModelRequest" 'cwd "/tmp/project"
                            'context_tokens 1200 'context_percent 4.6)
    (should (eq (herald-test-status "block:1") 'working))
    (should (equal (herald--format-context (gethash "block:1" herald--agents)) "1k 5%"))
    (herald-test-report "block:1" 'hook_event_name "Interrupt" 'cwd "/tmp/project")
    (should (eq (herald-test-status "block:1") 'idle))
    (herald-test-report "block:1" 'hook_event_name "UserPromptSubmit" 'cwd "/tmp/project")
    (herald-test-report "block:1" 'hook_event_name "Stop" 'cwd "/tmp/project")
    (should (eq (herald-test-status "block:1") 'done))
    ;; Codex's SessionEnd reason is always "other".
    (herald-test-report "block:1" 'hook_event_name "SessionEnd" 'reason "other")
    (should-not (gethash "block:1" herald--agents))
    (should (buffer-live-p terminal))))

(defun herald-test-run-codex-hook (input)
  "Run the hook script for Codex with stdin INPUT, an alist.
Codex's model cache knows one model.  Return the event passed to Emacs."
  (let ((home (make-temp-file "herald-codex" t)))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "models_cache.json" home)
            (insert (json-serialize
                     '((models . [((slug . "gpt-test") (display_name . "GPT-Test")
                                   (context_window . 200000)
                                   (effective_context_window_percent . 95))])))))
          (let ((form (nth 1 (herald-test-run-hook
                              (list "REX_BLOCK=block:4" (concat "CODEX_HOME=" home))
                              (json-serialize input) "codex"))))
            (should (equal (nth 1 form) "block:4"))
            (json-parse-string (nth 2 form) :object-type 'alist :null-object nil)))
      (delete-directory home t))))

(ert-deftest herald-test-hook-reports-codex-events ()
  (let ((event (herald-test-run-codex-hook
                '((hook_event_name . "PermissionRequest") (session_id . "s")
                  (cwd . "/tmp/project") (model . "gpt-test") (turn_id . "t")
                  (tool_name . "Bash") (tool_input . ((command . "git push")))
                  (transcript_path . "/tmp/rollout.jsonl")))))
    (should (equal (alist-get 'hook_event_name event) "PermissionRequest"))
    (should (equal (alist-get 'model_name event) "GPT-Test"))
    (should (equal (alist-get 'message event) "Approve git push"))
    (should (equal (alist-get 'cwd event) "/tmp/project"))
    (should (equal (alist-get 'transcript_path event) "/tmp/rollout.jsonl"))
    (should (natnump (alist-get 'pid event)))
    (should-not (assq 'tool_input event)))
  ;; Codex's description of the call says it best.
  (should (equal (alist-get 'message
                            (herald-test-run-codex-hook
                             '((hook_event_name . "PermissionRequest")
                               (model . "gpt-test") (tool_name . "Bash")
                               (tool_input . ((command . "git push")
                                              (description . "Push to origin"))))))
                 "Push to origin"))
  ;; A tool input that is not an object names the tool instead.
  (should (equal (alist-get 'message
                            (herald-test-run-codex-hook
                             '((hook_event_name . "PermissionRequest")
                               (model . "gpt-test") (tool_name . "apply_patch")
                               (tool_input . "*** Begin Patch"))))
                 "Approve apply_patch"))
  ;; A model missing from the cache keeps its slug.
  (should (equal (alist-get 'model_name
                            (herald-test-run-codex-hook
                             '((hook_event_name . "Stop") (model . "gpt-new"))))
                 "gpt-new")))

(ert-deftest herald-test-hook-reports-codex-context ()
  (let ((event (herald-test-run-codex-hook
                '((hook_event_name . "PostModelRequest") (model . "gpt-test")
                  (kind . "sampling") (status . "completed")
                  (token_usage . ((input_tokens . 18000) (cached_input_tokens . 9000)
                                  (output_tokens . 1000) (reasoning_output_tokens . 0)
                                  (total_tokens . 19000)))))))
    (should (equal (alist-get 'context_tokens event) 19000))
    ;; Out of the 95% of the window Codex lets the model use.
    (should (= (alist-get 'context_percent event) 10)))
  ;; A subagent's model and context use are not the agent's.
  (let ((event (herald-test-run-codex-hook
                '((hook_event_name . "PostModelRequest") (model . "gpt-test")
                  (agent_id . "a1") (kind . "sampling")
                  (token_usage . ((total_tokens . 5)))))))
    (should (equal (alist-get 'agent_id event) "a1"))
    (should-not (assq 'model_name event))
    (should-not (assq 'context_tokens event)))
  ;; Nor is a compaction's.
  (should-not (assq 'context_tokens
                    (herald-test-run-codex-hook
                     '((hook_event_name . "PostModelRequest") (model . "gpt-test")
                       (kind . "foreground_compaction")
                       (token_usage . ((total_tokens . 5))))))))

(ert-deftest herald-test-codex-args ()
  (let* ((args (herald--integration-args "/usr/local/bin/codex"))
         (hook (concat (shell-quote-argument
                        (expand-file-name "bin/herald-hook" herald--root))
                       " codex"))
         (overrides (seq-remove (lambda (arg) (equal arg "-c")) (cdr args))))
    (should (equal (car args) "--no-daemon"))
    (should (= (length (cdr args)) (* 2 (length herald--codex-hooks))))
    (dolist (hook-event herald--codex-hooks)
      (should (seq-some (lambda (arg)
                          (string-prefix-p (format "hooks.%s=" (car hook-event)) arg))
                        overrides)))
    (dolist (override overrides)
      (should (string-search (concat "command=" (herald--toml-string hook)) override)))
    (should (seq-some (lambda (arg) (string-search ",async=true}" arg)) overrides))
    (should (equal (herald--toml-string "a \"b\" \\ c\n")
                   "\"a \\\"b\\\" \\\\ c\\n\""))))

(defconst herald-test-codex-transcript-lines
  '(((timestamp . "t") (ordinal . 0) (type . "session_meta")
     (payload . ((id . "s1") (cwd . "/src"))))
    ((type . "response_item")
     (payload . ((type . "message") (role . "user")
                 (content . [((type . "input_text")
                              (text . "<environment_context>x</environment_context>"))]))))
    ((type . "event_msg")
     (payload . ((type . "item_completed")
                 (item . ((type . "UserMessage")
                          (content . [((type . "text") (text . "Fix the bug"))]))))))
    ((type . "event_msg")
     (payload . ((type . "item_completed")
                 (item . ((type . "AgentMessage")
                          (content . [((type . "Text") (text . "Looking."))]))))))
    ((type . "event_msg")
     (payload . ((type . "item_completed")
                 (item . ((type . "Reasoning") (summary . "hmm"))))))
    ((type . "event_msg")
     (payload . ((type . "item_completed")
                 (item . ((type . "CommandExecution")
                          (command . ["/bin/zsh" "-lc" "make test"])
                          (aggregated_output . "ok"))))))
    ((type . "event_msg")
     (payload . ((type . "item_completed")
                 (item . ((type . "FileChange")
                          (changes . ((/src/herald.el . ((type . "update"))))))))))
    ((type . "event_msg")
     (payload . ((type . "item_completed")
                 (item . ((type . "AgentMessage")
                          (content . [((type . "Text") (text . "Fixed it."))]))))))
    ((type . "event_msg")
     (payload . ((type . "item_completed")
                 (item . ((type . "UserMessage")
                          (content . [((type . "text") (text . "Next"))]))))))
    ((type . "event_msg") (payload . ((type . "turn_aborted") (reason . "interrupted")))))
  "A Codex rollout, one JSON object per element.")

(ert-deftest herald-test-codex-transcript-renders-markdown ()
  (let ((file (make-temp-file "rollout" nil ".jsonl")))
    (unwind-protect
        (progn
          (with-temp-file file
            (dolist (line herald-test-codex-transcript-lines)
              (insert (json-serialize line) "\n")))
          (should (eq (herald--transcript-kind file) 'codex))
          (should (equal (herald-test-transcript-markdown file)
                         "# You

Fix the bug

## Codex

Looking.

- `Shell: make test`
- `Edit: /src/herald.el`

Fixed it.

# You

Next

*Interrupted*

")))
      (delete-file file))))

(ert-deftest herald-test-codex-command ()
  (should (equal (herald--codex-command '("/bin/zsh" "-lc" "ls -a")) "ls -a"))
  (should (equal (herald--codex-command '("git" "commit" "-m" "a b"))
                 "git commit -m \"a b\""))
  (should (equal (herald--codex-command "ls") "ls")))

(ert-deftest herald-test-directory-title-is-no-title ()
  ;; Codex titles its terminal with the directory's name.
  (herald-test-with-terminal terminal
    (herald-test-report "block:1" 'hook_event_name "SessionStart" 'cwd "/tmp/project")
    (let ((agent (gethash "block:1" herald--agents)))
      (with-current-buffer terminal
        (setq-local ghostel-title "⠋ project"))
      (should (equal (herald--agent-title agent) ""))
      (with-current-buffer terminal
        (setq-local ghostel-title "Fix login"))
      (should (equal (herald--agent-title agent) "Fix login")))))

(ert-deftest herald-test-codex-prompt-file ()
  (should (string-match-p herald--prompt-file-regexp
                          "/Users/me/.codex/editor/.tmpqHeODU.md"))
  (should-not (string-match-p herald--prompt-file-regexp
                              "/Users/me/.codex/editor/sub/notes.txt")))

;;; herald-test.el ends here
