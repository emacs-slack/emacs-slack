;;; slack-file-hydration-test.el --- tests for message file hydration -*- lexical-binding: t; -*-

(require 'ert)
(require 'slack-message-event)

(ert-deftest slack-file-hydration-test-reuses-complete-cache ()
  "A complete cached file replaces a lightweight message payload."
  (let* ((cached (slack-file-create
                  '(:id "F1"
                    :title "image.png"
                    :permalink "https://example.test/file/F1")))
         (team (make-instance 'slack-team :id "T1"))
         (message (slack-message-create
                   '(:type "message" :channel "C1" :ts "1"
                     :files ((:id "F1")))
                   team)))
    (cl-letf (((symbol-function 'slack-file-find)
               (lambda (_id _team) cached)))
      (slack-message-set-file message '(:files ((:id "F1"))) team))
    (should (eq cached (car (oref message files))))))

(ert-deftest slack-file-hydration-test-deduplicates-in-flight-requests ()
  "Concurrent requests for one file share one request and all callbacks."
  (let* ((slack-file-info-in-flight (make-hash-table :test #'equal))
         (team (make-instance 'slack-team :id "T1"))
         (request nil)
         (request-count 0)
         (callbacks 0))
    (cl-letf (((symbol-function 'slack-request)
               (lambda (created)
                 (setq request created)
                 (cl-incf request-count))))
      (slack-file-request-info "F1" 1 team
                               (lambda (_file _team) (cl-incf callbacks)))
      (slack-file-request-info "F1" 1 team
                               (lambda (_file _team) (cl-incf callbacks)))
      (should (= 1 request-count))
      (funcall (oref request success)
               :data '(:ok t
                       :file (:id "F1" :permalink "https://example.test/file/F1")
                       :comments nil))
      (should (= 2 callbacks))
      (should-not (gethash (list team "F1" 1) slack-file-info-in-flight)))))

(ert-deftest slack-file-hydration-test-errors-allow-retry ()
  "API and transport errors clear the pending request state."
  (let* ((slack-file-info-in-flight (make-hash-table :test #'equal))
         (team (make-instance 'slack-team :id "T1"))
         (requests nil))
    (cl-letf (((symbol-function 'slack-request)
               (lambda (request) (push request requests))))
      (slack-file-request-info "F1" 1 team)
      (funcall (oref (car requests) success)
               :data '(:ok :json-false :error "file_not_found"))
      (should-not (gethash (list team "F1" 1) slack-file-info-in-flight))
      (slack-file-request-info "F1" 1 team)
      (funcall (oref (car requests) error) :error-thrown '(error network))
      (should-not (gethash (list team "F1" 1) slack-file-info-in-flight))
      (should (= 2 (length requests))))))

(ert-deftest slack-file-hydration-test-replaces-incomplete-cache ()
  "Complete metadata replaces an incomplete cached file without losing its ID."
  (let* ((old (slack-file-create '(:id "F1")))
         (full (slack-file-create
                '(:id "F1" :permalink "https://example.test/file/F1")))
         (team (make-instance 'slack-team :id "T1")))
    (puthash "F1" old (oref team files))
    (oset team file-ids '("F1"))
    (slack-file-pushnew full team)
    (should (eq full (slack-file-find "F1" team)))
    (should (equal '("F1") (oref team file-ids)))))

(ert-deftest slack-file-hydration-test-replaces-visible-message ()
  "Hydration replaces a visible message after its file is fetched."
  (let* ((stub (slack-file-create '(:id "F1")))
         (full (slack-file-create
                '(:id "F1" :permalink "https://example.test/file/F1")))
         (team (make-instance 'slack-team :id "T1"))
         (room (make-instance 'slack-channel :id "C1"))
         (message (make-instance 'slack-message
                                 :channel "C1"
                                 :ts "1"
                                 :files (list stub)))
         (replaced nil))
    (cl-letf (((symbol-function 'slack-file-request-info)
               (lambda (_id _page _team callback)
                 (funcall callback full team)))
              ((symbol-function 'slack-room-find)
               (lambda (&rest _args) room))
              ((symbol-function 'slack-room-find-message)
               (lambda (&rest _args) message))
              ((symbol-function 'slack-message-replace-buffer)
               (lambda (&rest _args) (setq replaced t))))
      (slack-message-event-hydrate-files message team))
    (should (eq full (car (oref message files))))
    (should replaced)))

;;; slack-file-hydration-test.el ends here
