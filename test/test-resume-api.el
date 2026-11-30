;;; test-resume-api.el --- Public resume lifecycle tests -*- lexical-binding: t; -*-

;;; Commentary:
;; Keep agent-shell's real state, accessors and event subscriptions.  Replace
;; only process launch, then drive the same public initialization events.

;;; Code:

(require 'ert)
(require 'agent-recall)

(defmacro agent-recall-resume-test--with-shell (&rest body)
  "Run BODY with an isolated shell, config, directory and transcript."
  (declare (indent 0))
  `(let* ((root (make-temp-file "recall-resume-" t))
          (directory (file-name-as-directory root))
          (file (expand-file-name "archive.md" root))
          (shell (generate-new-buffer " *recall-resume-test*"))
          (config '((:identifier . fixture) (:client-maker . ignore)))
          (agent-recall-restore-functions nil)
          (agent-recall-resume-restore-preferences t)
          (agent-recall-resume-continue-transcript t)
          launches operation restored callbacks)
     (with-temp-file file
       (insert "---\nagent: Wrong Agent\nworking_directory: /wrong\n---\nOld history\n"))
     (with-current-buffer shell
       (setq major-mode 'agent-shell-mode)
       (setq-local default-directory directory)
       (setq-local agent-shell--state (agent-shell--make-state :buffer shell))
       (setq-local agent-shell--transcript-file "fresh.md"))
     (unwind-protect
         (cl-letf (((symbol-function 'agent-shell--start)
                    (lambda (&rest args)
                      (push (cons default-directory args) launches)
                      (with-current-buffer shell
                        (map-put! agent-shell--state :agent-config (plist-get args :config)))
                      shell))
                   ((symbol-function 'agent-shell-select-config)
                    (lambda (&rest _) (ert-fail "Unexpected config picker")))
                   ((symbol-function 'agent-recall-metadata)
                    (lambda (&rest _) (ert-fail "Unexpected bare-ID metadata lookup"))))
           ,@body)
       (when (and operation (eq (agent-recall-resume-operation-status operation) 'pending))
         (agent-recall-resume-cancel operation))
       (when (buffer-live-p shell) (kill-buffer shell))
       (sleep-for 0.01)
       (delete-directory root t))))

(defun agent-recall-resume-test--session (shell id &optional pending)
  "Initialize SHELL with ID, leaving PENDING history to replay if non-nil."
  (with-current-buffer shell
    (map-put! (map-elt agent-shell--state :session) :id id)
    (map-put! agent-shell--state :pending-restore pending)
    (agent-shell--emit-event :event 'init-session)))

(defun agent-recall-resume-test--ready (shell)
  "Finish initialization of SHELL and emit its public completion event."
  (with-current-buffer shell
    (map-put! agent-shell--state :pending-restore nil)
    (map-put! agent-shell--state :init-finished t)
    (agent-shell--emit-event :event 'init-finished)))

(ert-deftest recall-resume-api-explicit-inputs-and-deferred-success ()
  (agent-recall-resume-test--with-shell
    (setq agent-recall-restore-functions
          (list (lambda (data buffer)
                  (should (eq buffer shell))
                  (should (agent-shell-initialized-p :shell-buffer buffer))
                  (push (alist-get 'custom data) restored))))
    (setq operation (agent-recall-resume-session
                     :session-id "opaque/id:with-scope" :config config :directory directory
                     :transcript-file file :metadata '((custom . kept))
                     :on-success (lambda (op)
                                   (should (eq op operation))
                                   (should (equal restored '(kept)))
                                   (push 'success callbacks))))
    (should (eq shell (agent-recall-resume-operation-buffer operation)))
    (should (equal config (plist-get (cdar launches) :config)))
    (should (equal directory (plist-get (cdar launches) :cwd)))
    (should (equal directory (caar launches)))
    (should (eq 'new (plist-get (cdar launches) :session-strategy)))
    (should (plist-get (cdar launches) :no-focus))
    (should-not callbacks)
    (agent-recall-resume-test--session shell "opaque/id:with-scope" '((:prompt-turns . (old))))
    (should-not restored)
    (should (equal "fresh.md" (buffer-local-value 'agent-shell--transcript-file shell)))
    (with-current-buffer shell (agent-shell--emit-event :event 'session-restored))
    (should (eq 'pending (agent-recall-resume-operation-status operation)))
    (agent-recall-resume-test--ready shell)
    (should (eq 'succeeded (agent-recall-resume-operation-status operation)))
    (should (equal file (buffer-local-value 'agent-shell--transcript-file shell)))
    (should-not callbacks)
    (sleep-for 0.01)
    (should (equal '(success) callbacks))
    (agent-recall-resume-test--ready shell)
    (sleep-for 0.01)
    (should (equal '(success) callbacks))
    (should-not (agent-recall-resume-operation-subscription operation))
    (should-not (agent-recall-resume-operation-timer operation))))

(ert-deftest recall-resume-api-transcript-free-and-no-implicit-metadata ()
  (agent-recall-resume-test--with-shell
    (setq operation (agent-recall-resume-session
                     :session-id "native" :config config :directory directory))
    (agent-recall-resume-test--session shell "native")
    (agent-recall-resume-test--ready shell)
    (should (eq 'succeeded (agent-recall-resume-operation-status operation)))
    (should (equal "fresh.md" (buffer-local-value 'agent-shell--transcript-file shell)))))

(ert-deftest recall-resume-api-honors-restoration-options ()
  (dolist (preferences '(t nil))
    (dolist (continue '(t nil))
      (agent-recall-resume-test--with-shell
        (setq agent-recall-resume-restore-preferences preferences
              agent-recall-resume-continue-transcript continue
              agent-recall-restore-functions (list (lambda (&rest _) (push t restored))))
        (setq operation (agent-recall-resume-session
                         :session-id "native" :config config :directory directory
                         :transcript-file file :metadata '((model . "model-a"))))
        (should (eq (and preferences t)
                    (and (map-elt (plist-get (cdar launches) :config) :default-model-id) t)))
        (agent-recall-resume-test--session shell "native")
        (agent-recall-resume-test--ready shell)
        (should (eq preferences (and restored t)))
        (should (equal (if continue file "fresh.md")
                       (buffer-local-value 'agent-shell--transcript-file shell)))))))

(ert-deftest recall-resume-api-ask-needs-explicit-noninteractive-decision ()
  (agent-recall-resume-test--with-shell
    (setq agent-recall-resume-restore-preferences 'ask)
    (should-error (agent-recall-resume-session
                   :session-id "native" :config config :directory directory
                   :metadata '((custom . saved))) :type 'user-error)
    (should-not launches)
    (setq operation (agent-recall-resume-session
                     :session-id "native" :config config :directory directory
                     :metadata '((custom . saved)) :restore-preferences nil))
    (agent-recall-resume-test--session shell "native")
    (agent-recall-resume-test--ready shell)
    (should (eq 'succeeded (agent-recall-resume-operation-status operation)))))

(ert-deftest recall-resume-api-fallback-never-restores-old-data ()
  (agent-recall-resume-test--with-shell
    (setq agent-recall-restore-functions (list (lambda (&rest _) (push t restored))))
    (setq operation (agent-recall-resume-session
                     :session-id "wanted" :config config :directory directory
                     :transcript-file file :metadata '((custom . saved))
                     :on-failure (lambda (_) (push 'failed callbacks))))
    (agent-recall-resume-test--session shell "fallback")
    (agent-recall-resume-test--ready shell)
    (sleep-for 0.01)
    (should (eq 'failed (agent-recall-resume-operation-status operation)))
    (should (eq 'different-session (plist-get (agent-recall-resume-operation-error operation) :reason)))
    (should (equal "fallback" (plist-get (agent-recall-resume-operation-error operation) :actual-session-id)))
    (should (equal "fresh.md" (buffer-local-value 'agent-shell--transcript-file shell)))
    (should-not restored)
    (should (equal '(failed) callbacks))))

(ert-deftest recall-resume-api-cancel-timeout-and-failure-ignore-late-events ()
  (dolist (reason '(cancelled timeout agent-error unsupported shell-closed))
    (agent-recall-resume-test--with-shell
      (setq agent-recall-restore-functions (list (lambda (&rest _) (push t restored))))
      (setq operation (agent-recall-resume-session
                       :session-id "native" :config config :directory directory
                       :transcript-file file :metadata '((custom . saved))
                       :timeout (if (eq reason 'timeout) 0.01 60)
                       :on-success (lambda (_) (push 'success callbacks))
                       :on-failure (lambda (_) (push 'failure callbacks))))
      (pcase reason
        ('cancelled (agent-recall-resume-cancel operation))
        ('timeout (sleep-for 0.03))
        (_ (with-current-buffer shell
             (agent-shell--emit-event :event (pcase reason
                                              ('agent-error 'error)
                                              ('unsupported 'init-handshake)
                                              (_ 'clean-up))))))
      (agent-recall-resume-test--session shell "native")
      (agent-recall-resume-test--ready shell)
      (sleep-for 0.01)
      (should (eq reason (plist-get (agent-recall-resume-operation-error operation) :reason)))
      (should-not restored)
      (should (equal "fresh.md" (buffer-local-value 'agent-shell--transcript-file shell)))
      (should (equal '(failure) callbacks))
      (should-not (agent-recall-resume-operation-subscription operation))
      (should-not (agent-recall-resume-operation-timer operation)))))

(ert-deftest recall-resume-api-launch-error-and-quit-are-observable ()
  (dolist (signal '(error quit))
    (agent-recall-resume-test--with-shell
      (cl-letf (((symbol-function 'agent-shell--start)
                 (lambda (&rest _) (signal signal '("launch failed")))))
        (setq operation (agent-recall-resume-session
                         :session-id "native" :config config :directory directory
                         :on-failure (lambda (_) (push t callbacks)))))
      (should-not callbacks)
      (sleep-for 0.01)
      (should (equal '(t) callbacks))
      (should (eq (if (eq signal 'quit) 'cancelled 'launch-error)
                  (plist-get (agent-recall-resume-operation-error operation) :reason))))))

(ert-deftest recall-resume-api-validates-before-launch ()
  (agent-recall-resume-test--with-shell
    (dolist (invalid '((:session-id " ") (:session-id 3) (:config nil)
                       (:config ((:client-maker . 42))) (:directory "/no/such/directory")
                       (:transcript-file "/no/such/transcript") (:metadata (broken))
                       (:restore-preferences ask) (:timeout 0) (:timeout -1)
                       (:display bad-display) (:on-success 42) (:on-failure 42)
                       (:reuse-buffer "missing")))
      (should-error (apply #'agent-recall-resume-session
                           (append invalid (list :session-id "native" :config config :directory directory)))
                    :type 'user-error))
    (should-not launches)))

(ert-deftest recall-resume-api-explicit-reuse-preserves-live-shell ()
  (agent-recall-resume-test--with-shell
    (setq operation (agent-recall-resume-session
                     :session-id "native" :config config :directory directory))
    ;; A pending shell cannot be reused to accidentally launch another one.
    (should-error (agent-recall-resume-session
                   :session-id "native" :config config :directory directory :reuse-buffer shell)
                  :type 'user-error)
    (agent-recall-resume-test--session shell "native")
    (agent-recall-resume-test--ready shell)
    (setq agent-recall-restore-functions (list (lambda (&rest _) (push t restored))))
    (setq operation (agent-recall-resume-session
                     :session-id "native" :config config :directory directory :reuse-buffer shell
                     :transcript-file file :metadata '((custom . saved))
                     :on-success (lambda (_) (push t callbacks))))
    (should-not callbacks)
    (sleep-for 0.01)
    (should (eq 'succeeded (agent-recall-resume-operation-status operation)))
    (should (agent-recall-resume-operation-reused-p operation))
    (should (= 1 (length launches)))
    (should (equal '(t) callbacks))
    (should-not restored)
    (should (equal "fresh.md" (buffer-local-value 'agent-shell--transcript-file shell)))))

(ert-deftest recall-resume-api-rejects-reuse-identity-collisions ()
  (agent-recall-resume-test--with-shell
    (with-current-buffer shell (map-put! agent-shell--state :agent-config config))
    (agent-recall-resume-test--session shell "native")
    (agent-recall-resume-test--ready shell)
    (dolist (override (list '(:session-id "other")
                            '(:config ((:identifier . other) (:client-maker . ignore)))
                            (list :directory temporary-file-directory)))
      (should-error (apply #'agent-recall-resume-session
                           (append override (list :session-id "native" :config config
                                                  :directory directory :reuse-buffer shell)))
                    :type 'user-error))
    (should-not launches)))

(ert-deftest recall-resume-api-display-policy-and-error ()
  (dolist (failure '(error quit))
    (agent-recall-resume-test--with-shell
      (setq operation (agent-recall-resume-session
                       :session-id "native" :config config :directory directory
                       :display (lambda (buffer)
                                  (should (eq shell buffer))
                                  (signal failure '("display failed")))))
      (should (eq (if (eq failure 'quit) 'cancelled 'display-error)
                  (plist-get (agent-recall-resume-operation-error operation) :reason)))
      (should (eq shell (agent-recall-resume-operation-buffer operation))))))

(ert-deftest recall-resume-api-callbacks-never-fire-inside-display ()
  (agent-recall-resume-test--with-shell
    (setq operation (agent-recall-resume-session
                     :session-id "native" :config config :directory directory
                     :on-success (lambda (_) (push t callbacks))
                     :display (lambda (_)
                                (agent-recall-resume-test--session shell "native")
                                (agent-recall-resume-test--ready shell)
                                (sleep-for 0.01)
                                (should-not callbacks))))
    (sleep-for 0.01)
    (should (equal '(t) callbacks))))

(ert-deftest recall-resume-api-hook-errors-do-not-break-completion ()
  (agent-recall-resume-test--with-shell
    (setq agent-recall-restore-functions
          (list (lambda (&rest _) (error "restore failed"))
                (lambda (&rest _) (push 'restored restored))))
    (setq operation (agent-recall-resume-session
                     :session-id "native" :config config :directory directory
                     :metadata '((custom . saved))
                     :on-success (lambda (_) (push 'success callbacks) (error "callback failed"))))
    (agent-recall-resume-test--session shell "native")
    (agent-recall-resume-test--ready shell)
    (sleep-for 0.01)
    (should (eq 'succeeded (agent-recall-resume-operation-status operation)))
    (should (equal '(restored) restored))
    (should (equal '(success) callbacks))
    (should (= 2 (length (agent-recall-resume-operation-warnings operation))))))

(ert-deftest recall-resume-api-bootstrap-preferences-stop-on-cancel-or-fallback ()
  (dolist (cancel '(t nil))
    (agent-recall-resume-test--with-shell
      (setq operation (agent-recall-resume-session
                       :session-id "wanted" :config config :directory directory
                       :metadata '((model . "model-a") (permission-mode . "auto"))))
      (let ((effective (plist-get (cdar launches) :config)))
        (cl-letf (((symbol-function 'agent-shell--get-available-models)
                   (lambda (_) '(((:model-id . "model-a")))))
                  ((symbol-function 'agent-shell--get-available-modes)
                   (lambda (_) '(((:id . "auto"))))))
          (agent-recall-resume-test--session shell "wanted")
          (with-current-buffer shell
            (should (equal "model-a" (funcall (map-elt effective :default-model-id))))
            (should (equal "auto" (funcall (map-elt effective :default-session-mode-id)))))
          (if cancel
              (agent-recall-resume-cancel operation)
            (agent-recall-resume-test--session shell "fallback"))
          (with-current-buffer shell
            (should-not (funcall (map-elt effective :default-model-id)))
            (should-not (funcall (map-elt effective :default-session-mode-id)))))))))

(ert-deftest recall-resume-api-hooks-changing-identity-cannot-attach-archive ()
  (dolist (change '(session kill cancel))
    (agent-recall-resume-test--with-shell
      (setq agent-recall-restore-functions
            (list (lambda (_metadata buffer)
                    (pcase change
                      ('session (map-put! (map-elt agent-shell--state :session) :id "changed"))
                      ('kill (kill-buffer buffer))
                      ('cancel (agent-recall-resume-cancel operation))))))
      (setq operation (agent-recall-resume-session
                       :session-id "native" :config config :directory directory
                       :transcript-file file :metadata '((custom . saved))
                       :on-success (lambda (_) (push 'success callbacks))
                       :on-failure (lambda (_) (push 'failure callbacks))))
      (agent-recall-resume-test--session shell "native")
      (agent-recall-resume-test--ready shell)
      (sleep-for 0.01)
      (should (equal '(failure) callbacks))
      (should (eq (pcase change ('session 'different-session) ('kill 'shell-closed) (_ 'cancelled))
                  (plist-get (agent-recall-resume-operation-error operation) :reason)))
      (when (buffer-live-p shell)
        (should (equal "fresh.md" (buffer-local-value 'agent-shell--transcript-file shell)))))))

(ert-deftest recall-resume-api-reuse-rejects-config-changed-after-launch ()
  (agent-recall-resume-test--with-shell
    (setq operation (agent-recall-resume-session
                     :session-id "native" :config config :directory directory))
    (agent-recall-resume-test--session shell "native")
    (agent-recall-resume-test--ready shell)
    (with-current-buffer shell
      (map-put! agent-shell--state :agent-config
                '((:identifier . other) (:client-maker . ignore))))
    (should-error (agent-recall-resume-session
                   :session-id "native" :config config :directory directory :reuse-buffer shell)
                  :type 'user-error)
    (should (= 1 (length launches)))))

(provide 'test-resume-api)
;;; test-resume-api.el ends here
