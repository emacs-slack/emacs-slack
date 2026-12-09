;;; slack-scheduled-messages-test.el --- tests for scheduled messages -*- lexical-binding: t; -*-

(require 'ert)
(require 'slack-scheduled-messages-buffer)

(defconst slack-scheduled-messages-test--uuid-regexp
  "\\`[0-9a-f]\\{8\\}-[0-9a-f]\\{4\\}-4[0-9a-f]\\{3\\}-[89ab][0-9a-f]\\{3\\}-[0-9a-f]\\{12\\}\\'"
  "A version 4 UUID in lower case, with the variant of RFC 9562.")

(ert-deftest slack-scheduled-messages-test-uuid ()
  "`slack-uuid' gives a version 4 UUID, a new one at each call."
  (let ((uuids (cl-loop repeat 100 collect (slack-uuid))))
    (dolist (uuid uuids)
      (should (string-match-p slack-scheduled-messages-test--uuid-regexp uuid)))
    (should (equal 100 (length (delete-dups (copy-sequence uuids)))))))

(ert-deftest slack-scheduled-messages-test-request-gives-client-msg-id ()
  "Scheduling a message sends a UUID as its client_msg_id.
It needs no package beyond those emacs-slack requires."
  (slack-test-setup
    (oset team token "xoxc-token-for-tests")
    (let ((request nil))
      (cl-letf (((symbol-function 'slack-request)
                 (lambda (req) (setq request req))))
        (slack-schedule-message-request team channel-id "hello" "1900000000" #'ignore))
      (should request)
      (let ((data (oref request data)))
        (should (string-match "name=\"client_msg_id\"\r\n\r\n\\([^\r]+\\)\r\n" data))
        (should (string-match-p slack-scheduled-messages-test--uuid-regexp
                                (match-string 1 data)))))))

;;; slack-scheduled-messages-test.el ends here
