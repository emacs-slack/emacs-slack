;;; slack-thread-subscription-test.el --- followed thread coverage -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Slack keeps thread subscriptions on the server: `subscriptions.thread.*'
;; follows a thread, and `thread_subscribed' / `thread_unsubscribed' report
;; the change.  The client mirrors that state locally, and the mirror is what
;; decides whether a reply raises an alert (`slack-message-notify-p' ->
;; `slack-message-subscribed-thread-message-p'), so any hole in the mirror is
;; a thread that silently stops notifying.
;;
;; Three holes are pinned here, each from the user-visible symptom:
;;
;; 1. The mirror is only written by live websocket events, and only when the
;;    thread root happens to be in the room store.  A thread followed before
;;    Emacs started, or a root older than the loaded history, is invisible.
;;
;; 2. Nothing reads the server's subscription list on connect, so a restart
;;    forgets every followed thread.
;;
;; 3. Nothing follows a thread the user takes part in.  Slack's web client
;;    subscribes as soon as you post, which is why replies to your own
;;    threads arrive at all.
;;
;; The tests drive the same entry points the mode uses: thread events through
;; `slack-event-update', the connect path through `slack-team-open-ws', and the
;; "would this alert?" question through `slack-message-notify-p'.

;;; Code:

(require 'ert)
(require 'slack-room)
(require 'slack-team)
(require 'slack-channel)
(require 'slack-message)
(require 'slack-create-message)
(require 'slack-message-notification)
(require 'slack-message-event)
(require 'slack-thread)
(require 'slack-thread-event)
(require 'slack-thread-message-buffer)
(require 'slack-all-threads-buffer)
(require 'slack-websocket)

(defun slack-test-thread-load (team room thread-ts)
  "Store THREAD-TS and one reply in ROOM, as if history had been fetched."
  (slack-room-set-messages room
                           (list (slack-test-message team room thread-ts
                                                     "the root")
                                 (slack-test-message team room
                                                     (slack-test-ts 2)
                                                     "a reply" thread-ts))
                           team))

(defun slack-test-thread-reply-notifies-p (team room thread-ts)
  "Whether a reply in THREAD-TS of ROOM would raise an alert for TEAM.
Note the room is a plain channel that is not in `subscribed-channels', so the
answer comes from the thread subscription alone."
  ;; `slack-message-mentioned-p' reads the `self' profile; a registered team
  ;; always has one, `slack-test-setup' does not build it.
  (unless (slot-boundp team 'self)
    (oset team self (list :id (oref team self-id) :name "someone-else")))
  (let ((reply (slack-test-message team room (slack-test-ts 9)
                                   "another reply" thread-ts)))
    (slack-message-notify-p reply room team)))

(defun slack-test-thread-event-update (payload team)
  "Dispatch PAYLOAD as the thread event Slack would deliver for TEAM."
  (slack-event-update
   (slack-create-thread-subscribed-event payload)
   team))

;;; the subscription mirror must not depend on the root being loaded

(ert-deftest slack-test-thread-subscribed-without-loaded-root ()
  "A `thread_subscribed' event is remembered when the root is not loaded.
Slack reports subscriptions for threads whose root is older than the history
we hold.  Dropping the event loses the subscription for good, so the next
reply in that thread has to notify once the thread is visible."
  (slack-test-setup
    (let ((thread-ts (slack-test-ts 10)))
      (slack-test-thread-event-update
       (list :subscription (list :channel channel-id
                                 :thread_ts thread-ts
                                 :last_read thread-ts))
       team)
      ;; the root only shows up later, when the user opens the thread
      (slack-test-thread-load team channel thread-ts)
      (should (slack-test-thread-reply-notifies-p team channel thread-ts)))))

(ert-deftest slack-test-thread-unsubscribed-without-loaded-root ()
  "A `thread_unsubscribed' event is remembered when the root is not loaded.
Following a thread and then dropping it must not leave a subscription the
mirror will happily revive the next time the root is stored."
  (slack-test-setup
    (let ((thread-ts (slack-test-ts 11)))
      (slack-test-thread-event-update
       (list :subscription (list :channel channel-id
                                 :thread_ts thread-ts
                                 :last_read thread-ts))
       team)
      (slack-test-thread-load team channel thread-ts)
      (should (slack-test-thread-reply-notifies-p team channel thread-ts))
      ;; the thread is dropped from another client while its root is out of
      ;; the store again
      (slack-room-clear-messages channel)
      (slack-event-update
       (slack-create-thread-unsubscribed-event
        (list :subscription (list :channel channel-id
                                  :thread_ts thread-ts
                                  :last_read thread-ts)))
       team)
      (slack-test-thread-load team channel thread-ts)
      (should-not (slack-test-thread-reply-notifies-p team channel thread-ts)))))

(ert-deftest slack-test-loaded-root-subscribed-event-notifies ()
  "A subscription event for a loaded root keeps working as it always did.
This is the path that already exists; whatever replaces the local mirror has
to keep it working too."
  (slack-test-setup
    (let ((thread-ts (slack-test-ts 12)))
      (slack-test-thread-load team channel thread-ts)
      (slack-test-thread-event-update
       (list :subscription (list :channel channel-id
                                 :thread_ts thread-ts
                                 :last_read thread-ts))
       team)
      (should (slack-test-thread-reply-notifies-p team channel thread-ts)))))

(ert-deftest slack-test-unfollowed-thread-reply-does-not-notify ()
  "A reply in a thread nobody follows stays silent.
Without this, \"notify for every thread message\" would pass the tests above."
  (slack-test-setup
    (let ((thread-ts (slack-test-ts 13)))
      (slack-test-thread-load team channel thread-ts)
      (should-not (slack-test-thread-reply-notifies-p team channel thread-ts)))))

;;; connecting must re-read the subscriptions the server already holds

(defconst slack-test-team-id "T99999")

(defvar slack-test-open-handler nil
  "The `:on-open' callback recorded by a stubbed `websocket-open'.")

(defun slack-test-user-list-timers ()
  "The pending timers that would fetch the whole user list."
  (--filter (eq (timer--function it) #'slack--update-user-list-with-lock)
            timer-list))

(defun slack-test-cancel-user-list-timers ()
  "Cancel the timers `slack-test-user-list-timers' returns."
  (-each (slack-test-user-list-timers) #'cancel-timer))

(defmacro slack-test-with-stubbed-socket (team &rest body)
  "Run BODY with Slack's network and socket transport stubbed for TEAM.
`slack-request' answers rtm.connect, so `slack-authorize' runs to
completion, and conversations.list with no conversations, so the room
lists the socket opening asks for complete; it answers nothing else.
`websocket-open' records the callback registered with `:on-open' in
`slack-test-open-handler' instead of connecting.  Running that callback
is what a real socket does when the connection comes up.  The team
lookup table, the connect timeout timer and the user list refresh a
reconnection schedules are cleaned up afterwards."
  (declare (indent 1) (debug t))
  `(let ((slack-test-open-handler nil))
     (unwind-protect
         (cl-letf (((symbol-function 'slack-url-cookie-store) #'ignore)
                   ((symbol-function 'slack-request)
                    (lambda (req)
                      (cond
                       ((equal slack-rtm-connect-url (oref req url))
                        (funcall (oref req success)
                                 :data (list
                                        :url "wss://example.invalid/socket"
                                        :team (list :id slack-test-team-id
                                                    :name "test-team"
                                                    :domain "example")
                                        :self (list :id "U38383838"
                                                    :name "someone-else"))))
                       ((equal slack-conversations-list-url (oref req url))
                        (funcall (oref req success)
                                 :data (list :ok t :channels nil))))
                      req))
                   ((symbol-function 'websocket-open)
                    (lambda (_url &rest args)
                      (setq slack-test-open-handler (plist-get args :on-open))
                      nil)))
           ,@body)
       (slack-ws-cancel-connect-timeout-timer (oref ,team ws))
       (slack-test-cancel-user-list-timers)
       (remhash slack-test-team-id slack-tokens-by-id))))

(defun slack-test-thread-view (team room thread-ts)
  "The listing entry Slack reports for the followed THREAD-TS of ROOM."
  (slack-create-thread-view
   (list :root_msg (list :type "message"
                         :channel (oref room id)
                         :ts thread-ts
                         :user "U11111"
                         :text "the root"))
   team))

(ert-deftest slack-test-first-connect-refreshes-thread-subscriptions ()
  "The socket open that follows authorization applies the server's subscriptions.
A thread followed in another client, or before this Emacs started, is only
known to Slack: its `thread_subscribed' event is long gone.  The first
connection is the only chance to learn about it."
  (slack-test-setup
    (oset team id slack-test-team-id)
    (oset team token "xoxb-token-for-tests")
    (oset team ws (make-instance 'slack-team-ws))
    (let ((thread-ts (slack-test-ts 20))
          (views-called 0))
      (slack-test-thread-load team channel thread-ts)
      (should-not (slack-test-thread-reply-notifies-p team channel thread-ts))
      (slack-test-with-stubbed-socket team
        (cl-letf (((symbol-function 'slack-subscriptions-thread-get-view)
                   (lambda (_team &optional _current-ts after-success)
                     (cl-incf views-called)
                     (when (functionp after-success)
                       (funcall after-success 0 0
                                (list (slack-test-thread-view team channel thread-ts))
                                nil)))))
          (slack-authorize team)
          (should slack-test-open-handler)
          (funcall slack-test-open-handler nil)))
      (should (< 0 views-called))
      (should (slack-test-thread-reply-notifies-p team channel thread-ts)))))

(ert-deftest slack-test-reconnect-refreshes-thread-subscriptions ()
  "A reconnect re-reads the subscriptions too, not only the first connect.
The socket can be down for a while, and threads get followed and dropped in
the meantime, so whatever the first connect learned is stale by then."
  (slack-test-setup
    (oset team id slack-test-team-id)
    (oset team token "xoxb-token-for-tests")
    (oset team ws (make-instance 'slack-team-ws))
    (let ((thread-ts (slack-test-ts 21))
          (views-called 0))
      (slack-test-thread-load team channel thread-ts)
      (should-not (slack-test-thread-reply-notifies-p team channel thread-ts))
      (slack-test-with-stubbed-socket team
        (cl-letf (((symbol-function 'slack-team-find) (lambda (_id) team))
                  ((symbol-function 'slack-subscriptions-thread-get-view)
                   (lambda (_team &optional _current-ts after-success)
                     (cl-incf views-called)
                     (when (functionp after-success)
                       (funcall after-success 0 0
                                (list (slack-test-thread-view team channel thread-ts))
                                nil)))))
          (slack-ws--reconnect slack-test-team-id)
          (should slack-test-open-handler)
          (funcall slack-test-open-handler nil)))
      (should (< 0 views-called))
      (should (slack-test-thread-reply-notifies-p team channel thread-ts)))))

(ert-deftest slack-test-connect-drops-stale-thread-subscriptions ()
  "The server's list is authoritative when it is complete.
A thread unfollowed from another client is still flagged locally, and a
mirror that only ever adds subscriptions would never notice.  When the listing
is complete (`has-more' nil) the threads missing from it stop notifying, from
the cache and from the loaded roots alike."
  (slack-test-setup
    (oset team id slack-test-team-id)
    (oset team token "xoxb-token-for-tests")
    (oset team ws (make-instance 'slack-team-ws))
    (let ((thread-ts (slack-test-ts 22)))
      (slack-test-thread-load team channel thread-ts)
      (slack-test-thread-event-update
       (list :subscription (list :channel channel-id
                                 :thread_ts thread-ts
                                 :last_read thread-ts))
       team)
      (should (slack-test-thread-reply-notifies-p team channel thread-ts))
      (slack-test-with-stubbed-socket team
        (cl-letf (((symbol-function 'slack-subscriptions-thread-get-view)
                   (lambda (_team &optional _current-ts after-success)
                     ;; `has-more' is nil: nothing is followed any more,
                     ;; so this listing is the complete truth
                     (when (functionp after-success)
                       (funcall after-success 0 0 nil nil)))))
          (slack-authorize team)
          (should slack-test-open-handler)
          (funcall slack-test-open-handler nil)))
      (should-not (slack-test-thread-reply-notifies-p team channel thread-ts)))))

(ert-deftest slack-test-partial-thread-listing-keeps-subscriptions ()
  "A paginated listing does not drop threads it did not get to.
`subscriptions.thread.getView' pages through a window anchored on
`current_ts'.  Treating a page as the whole truth would silently unfollow
everything past the first page, and Slack never repeats a
`thread_subscribed' event, so nothing would restore it."
  (slack-test-setup
    (oset team id slack-test-team-id)
    (oset team token "xoxb-token-for-tests")
    (oset team ws (make-instance 'slack-team-ws))
    (let ((followed (slack-test-ts 23))
          (other (slack-test-ts 24)))
      (slack-test-thread-load team channel followed)
      (slack-test-thread-event-update
       (list :subscription (list :channel channel-id
                                 :thread_ts followed
                                 :last_read followed))
       team)
      (should (slack-test-thread-reply-notifies-p team channel followed))
      (slack-test-with-stubbed-socket team
        (cl-letf (((symbol-function 'slack-subscriptions-thread-get-view)
                   (lambda (_team &optional _current-ts after-success)
                     ;; page one only: the server reports more to come
                     (when (functionp after-success)
                       (funcall after-success 0 0
                                (list (slack-test-thread-view team channel other))
                                t)))))
          (slack-authorize team)
          (funcall slack-test-open-handler nil)))
      ;; the page we have is applied ...
      (should (slack-room-subscribed-thread-p channel other))
      ;; ... and the threads it did not mention are left alone
      (should (slack-test-thread-reply-notifies-p team channel followed)))))

(ert-deftest slack-test-connect-reads-thread-subscriptions-once ()
  "A connection asks for the followed threads once, after every room list.
The room lists come one conversation type at a time.  Asking after each
of them sent four requests per connection, and the first three ran
before the rooms of the later types were known, so the threads in those
rooms were skipped."
  (slack-test-setup
    (oset team id slack-test-team-id)
    (oset team token "xoxb-token-for-tests")
    (oset team ws (make-instance 'slack-team-ws))
    (let ((listed nil)
          (listed-when-asked nil))
      (slack-test-with-stubbed-socket team
        (cl-letf (((symbol-function 'slack-conversations-list)
                   (lambda (_team success-callback &optional types _include-archived)
                     (push (car types) listed)
                     (funcall success-callback nil nil nil)))
                  ((symbol-function 'slack-subscriptions-thread-get-view)
                   (lambda (&rest _args)
                     (push (reverse listed) listed-when-asked))))
          (slack-authorize team)
          (funcall slack-test-open-handler nil)))
      (should (equal '(("private_channel" "mpim" "im" "public_channel"))
                     listed-when-asked)))))

(ert-deftest slack-test-first-connect-skips-user-list ()
  "A first connection does not fetch the whole user list.
On a large workspace the list is dozens of pages, which compete with the
room lists for the rate limit; users are fetched as they are met."
  (slack-test-setup
    (oset team id slack-test-team-id)
    (oset team token "xoxb-token-for-tests")
    (oset team ws (make-instance 'slack-team-ws))
    (slack-test-with-stubbed-socket team
      (cl-letf (((symbol-function 'slack-subscriptions-thread-get-view) #'ignore))
        (slack-authorize team)
        (funcall slack-test-open-handler nil)
        (should-not (slack-test-user-list-timers))))))

(ert-deftest slack-test-reconnect-refreshes-user-list ()
  "A reconnection still refreshes the whole user list, as it always did."
  (slack-test-setup
    (oset team id slack-test-team-id)
    (oset team token "xoxb-token-for-tests")
    (oset team ws (make-instance 'slack-team-ws))
    (slack-test-with-stubbed-socket team
      (cl-letf (((symbol-function 'slack-team-find) (lambda (_id) team))
                ((symbol-function 'slack-subscriptions-thread-get-view) #'ignore))
        (slack-ws--reconnect slack-test-team-id)
        (funcall slack-test-open-handler nil)
        (should (slack-test-user-list-timers))))))

(ert-deftest slack-test-thread-view-outside-loaded-rooms ()
  "A followed thread in a room the team does not hold keeps its channel.
Archived channels are left out of the room lists.  The replies of their
threads were created without a channel, and each one logged an error."
  (slack-test-setup
    (let* ((errors nil)
           (view (cl-letf (((symbol-function 'slack-log)
                            (lambda (message _team &rest args)
                              (when (eq (plist-get args :level) 'error)
                                (push message errors)))))
                   (slack-create-thread-view
                    (list :root_msg (list :type "message"
                                          :channel "C22222"
                                          :ts (slack-test-ts 50)
                                          :user "U11111"
                                          :text "the root")
                          :latest_replies (list (list :type "message"
                                                      :ts (slack-test-ts 51)
                                                      :thread_ts (slack-test-ts 50)
                                                      :user "U11111"
                                                      :text "a reply")))
                    team))))
      (should-not errors)
      (should (equal "C22222" (oref (car (oref view latest-replies)) channel))))))

(ert-deftest slack-test-thread-reply-follows-the-thread ()
  "Replying in a thread asks Slack to follow it.
Slack's web client does this for you; without it the replies that follow are
delivered to nobody."
  (slack-test-setup
    (let ((thread-ts (slack-test-ts 30))
          (slack-thread-also-send-to-room nil)
          (added nil))
      (cl-letf (((symbol-function 'slack-message-send-internal) #'ignore)
                ((symbol-function 'slack-subscriptions-thread-add)
                 (lambda (room ts _team &optional _after-success)
                   (push (cons (oref room id) ts) added))))
        (slack-thread-send-message channel team "a reply" thread-ts))
      (should (equal (list (cons channel-id thread-ts)) added)))))

(ert-deftest slack-test-thread-reply-follow-respects-defcustom ()
  "With auto-following disabled the reply is still sent, and not followed."
  (slack-test-setup
    (let ((thread-ts (slack-test-ts 31))
          (slack-thread-also-send-to-room nil)
          (slack-auto-follow-thread-p nil)
          (sent 0)
          (added nil))
      (cl-letf (((symbol-function 'slack-message-send-internal)
                 (lambda (&rest _args) (cl-incf sent)))
                ((symbol-function 'slack-subscriptions-thread-add)
                 (lambda (room ts _team &optional _after-success)
                   (push (cons (oref room id) ts) added))))
        (slack-thread-send-message channel team "a reply" thread-ts))
      (should (equal 1 sent))
      (should-not added))))

;;; starting a thread follows it

(defun slack-test-root-message-update (team sender-id ts)
  "Deliver a root message from SENDER-ID at TS to TEAM, with the network and
the buffers stubbed out.  Return the threads followed on the way."
  (let* ((event (slack-create-message-event
                 ;; this is the shape of a plain `message' websocket event:
                 ;; the message fields sit on the event payload itself
                 (list :type "message"
                       :channel "C11111"
                       :ts ts
                       :user sender-id
                       :text "starting a thread")))
         (channel (gethash "C11111" (oref team channels)))
         (added nil))
    (cl-letf (((symbol-function 'slack-event-update-buffer) #'ignore)
              ((symbol-function 'slack-message-event-update-modeline) #'ignore)
              ((symbol-function 'slack-message-notify) #'ignore)
              ((symbol-function 'slack-room-find-or-fetch)
               (lambda (_channel _team callback) (funcall callback channel)))
              ((symbol-function 'slack-message-event-retrieve-users)
               (lambda (_event _message _team callback) (funcall callback)))
              ((symbol-function 'slack-subscriptions-thread-add)
               (lambda (room ts _team &optional _after-success)
                 (push (cons (oref room id) ts) added))))
      (slack-event-update event team))
    added))

(ert-deftest slack-test-own-root-message-follows-the-thread ()
  "A thread root posted by the user is followed as soon as it arrives.
Messages sent from another device do not go through
`slack-thread-send-message', so this is the only place that can catch them."
  (slack-test-setup
    (let ((ts (slack-test-ts 40)))
      (should (equal (list (cons channel-id ts))
                     (slack-test-root-message-update team (oref team self-id) ts))))))

(ert-deftest slack-test-other-root-message-does-not-follow ()
  "Somebody else's thread root is not followed; only threads you start are."
  (slack-test-setup
    (should-not (slack-test-root-message-update team "U11111" (slack-test-ts 41)))))

;;; slack-thread-subscription-test.el ends here
