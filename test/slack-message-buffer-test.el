;;; slack-message-buffer-test.el --- message buffer tests -*- lexical-binding: t; -*-

;; Covers redraws of the channel buffer: an async redraw must not move
;; point, since user fetches and other background work trigger them
;; while the user is scrolling.

(require 'ert)
(require 'eieio)
(require 'slack-message-buffer)
(require 'slack-block)
(require 'slack-reply-event)

(ert-deftest slack-message-buffer-test-redraw-keeps-point ()
  "Redrawing the buffer keeps point on the message it was on.
Deleting the drawn history used to leave point at `point-min', so a
background redraw (for instance when a lazy user fetch completed)
yanked the cursor to the beginning of the buffer mid-scroll."
  (slack-test-with-registered-team (team channel)
    (slack-room-set-messages
     channel
     (mapcar #'(lambda (n)
                 (slack-test-message team channel (slack-test-ts n)
                                     (format "message %s" n)))
             (number-sequence 1 5))
     team)
    (slack-room-add-range channel (slack-test-ts 1) (slack-test-ts 5))
    (let ((buffer (slack-create-message-buffer channel "" team)))
      (slack-buffer-init-buffer buffer)
      (with-current-buffer (slack-buffer-buffer buffer)
        (slack-buffer-goto (slack-test-ts 3))
        (should (equal (slack-test-ts 3) (slack-get-ts)))
        (slack-buffer-redraw buffer)
        (should (equal (slack-test-ts 3) (slack-get-ts)))))))

(ert-deftest slack-message-buffer-test-redraw-keeps-prompt-position ()
  "A redraw keeps point relative to the prompt when it was in the input area."
  (slack-test-with-registered-team (team channel)
    (slack-room-set-messages
     channel
     (mapcar #'(lambda (n)
                 (slack-test-message team channel (slack-test-ts n)
                                     (format "message %s" n)))
             (number-sequence 1 3))
     team)
    (slack-room-add-range channel (slack-test-ts 1) (slack-test-ts 3))
    (let ((buffer (slack-create-message-buffer channel "" team)))
      (slack-buffer-init-buffer buffer)
      (with-current-buffer (slack-buffer-buffer buffer)
        (goto-char (point-max))
        (let ((offset-from-end (- (point-max) (point))))
          (slack-buffer-redraw buffer)
          (should (= offset-from-end (- (point-max) (point)))))))))

(ert-deftest slack-message-buffer-test-immediate-read-debounces-live-marks ()
  "Live messages schedule one debounced mark instead of posting immediately."
  (slack-test-with-registered-team (team channel)
    (oset team mark-as-read-immediately t)
    (let* ((buffer (slack-create-message-buffer channel "" team))
           (message (slack-test-message team channel (slack-test-ts 1)
                                        "message"))
           (scheduled nil)
           (requested nil))
      (cl-letf (((symbol-function 'slack-buffer-in-current-frame)
                 (lambda (_buffer) t))
                ((symbol-function 'slack-buffer-update-mark)
                 (lambda (_buffer &rest args)
                   (setq scheduled (plist-get args :ts))))
                ((symbol-function 'slack-buffer-update-mark-request)
                 (lambda (&rest _args) (setq requested t)))
                ((symbol-function 'slack-buffer-insert-messages)
                 (lambda (&rest _args) nil)))
        (slack-buffer-update buffer message)
        (should (equal (slack-test-ts 1) scheduled))
        (should-not requested)))))

(ert-deftest slack-message-buffer-test-buffer-access-does-not-mark ()
  "Accessing an existing buffer does not post a read marker."
  (slack-test-with-registered-team (team channel)
    (oset team mark-as-read-immediately t)
    (let ((buffer (slack-create-message-buffer channel "" team))
          (requested 0))
      (cl-letf (((symbol-function 'slack-buffer-update-mark-request)
                 (lambda (&rest _args) (cl-incf requested))))
        (slack-buffer-buffer buffer)
        (slack-buffer-buffer buffer))
      (should (= 0 requested)))))

(ert-deftest slack-message-buffer-test-reply-event-debounces-mark ()
  "A reply event schedules a mark instead of posting one immediately."
  (slack-test-with-registered-team (team channel)
    (let* ((message (slack-test-message team channel (slack-test-ts 1)
                                        "reply"))
           (event (slack-create-reply-event nil))
           (scheduled nil)
           (requested nil))
      (cl-letf (((symbol-function 'slack-message-update-buffer) #'ignore)
                ((symbol-function 'slack-buffer-find)
                 (lambda (&rest _args) 'buffer))
                ((symbol-function 'slack-buffer-last-read)
                 (lambda (_buffer) "0"))
                ((symbol-function 'slack-buffer-update-mark)
                 (lambda (_buffer &rest args)
                   (setq scheduled (plist-get args :ts))))
                ((symbol-function 'slack-buffer-update-mark-request)
                 (lambda (&rest _args) (setq requested t))))
        (slack-event-update-buffer event message team))
      (should (equal (slack-test-ts 1) scheduled))
      (should-not requested))))

;;; slack-message-buffer-test.el ends here
