;;; test-embark.el --- Embark transcript actions -*- lexical-binding: t; -*-

;;; Commentary:
;; Exercise the registered action map and Embark's selection machinery.
;; Embark is optional at runtime; these tests run when it is installed.

;;; Code:

(require 'ert)
(require 'agent-recall)
(require 'embark nil t)

(defvar embark-indicators)
(defvar embark-prompter)
(defvar embark-confirm-act-all)
(defvar embark-selection-indicator)

(ert-deftest test-embark-standard-and-transcript-actions ()
  "Transcript candidates offer general actions alongside their own actions."
  (skip-unless (featurep 'embark))
  (let ((map (embark--action-keymap 'agent-recall-transcript nil)))
    (dolist (binding '(("SPC" . embark-select)
                       ("A" . embark-act-all)
                       ("S" . embark-collect)
                       ("E" . embark-export)
                       ("i" . embark-insert)
                       ("w" . embark-copy-as-kill)
                       ("o" . agent-recall-embark-open-other-window)
                       ("r" . agent-recall-embark-resume)
                       ("R" . agent-recall-embark-force-resume)
                       ("n" . agent-recall-embark-continue)
                       ("k" . agent-recall-embark-catalogue)))
      (should (eq (lookup-key map (kbd (car binding))) (cdr binding))))))

(ert-deftest test-embark-act-all-marked-transcripts ()
  "Acting on marked transcripts retains file payloads and skips unmarked ones."
  (skip-unless (featurep 'embark))
  (with-temp-buffer
    (let* ((map (embark--action-keymap 'agent-recall-transcript nil))
           (select (lookup-key map (kbd "SPC")))
           (candidates
            (mapcar (lambda (name)
                      (agent-recall--make-candidate
                       name (expand-file-name name temporary-file-directory)
                       nil 'browse))
                    '("first.md" "second.md" "third.md")))
           (embark-indicators nil)
           (embark-selection-indicator nil)
           (embark-confirm-act-all nil)
           (embark-prompter
            (lambda (action-map _update)
              (lookup-key action-map (kbd "o"))))
           opened)
      (should (eq select #'embark-select))
      ;; Mark all three, then toggle the first one off again.
      (dolist (candidate (append candidates (list (car candidates))))
        (embark--act select
                     (list :type 'agent-recall-transcript :target candidate
                           :orig-type 'agent-recall-transcript
                           :orig-target candidate)))
      (cl-letf (((symbol-function 'agent-recall--open-transcript)
                 (lambda (file &optional other-window)
                   (should other-window)
                   (push file opened))))
        (embark-act-all))
      (should (equal (nreverse opened)
                     (mapcar #'agent-recall--candidate-file
                             (cdr candidates)))))))

(provide 'test-embark)
;;; test-embark.el ends here
