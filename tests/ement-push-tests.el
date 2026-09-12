;;; ement-push-tests.el --- Matrix notification regression tests -*- lexical-binding: t; -*-
(require 'ert)
(require 'json)
(require 'ement-notify)

(defun ement-push-test--rules (rules)
  "Wrap RULES in account data."
  `(((type . "m.push_rules") (content (global . ,rules)))))

(defmacro ement-push-test--with (rules &rest body)
  "Evaluate BODY with a session, room, and event using RULES."
  (declare (indent 1))
  `(let* ((session (make-ement-session
                    :user (make-ement-user :id "@me:example.org")
                    :has-synced-p t
                    :account-data (ement-push-test--rules ,rules)))
          (room (make-ement-room :id "!room:example.org"
                                :summary '((m.joined_member_count . 2))))
          (event (make-ement-event :type "m.room.message"
                                  :sender (make-ement-user :id "@sender:example.org")
                                  :content '((body . "hello")))))
     ,@body))

(ert-deftest ement-push-priority-and-empty-actions ()
  (ement-push-test--with
      '((override . [((enabled . t) (actions . []))])
        (content . [((enabled . t) (pattern . "hello") (actions . ["notify"]))])
        (room . [((enabled . t) (rule_id . "!room:example.org") (actions . ["notify"]))]))
    (should-not (ement-push-notify-p (ement-push-actions event room session)))))

(ert-deftest ement-push-disabled-rule-and-first-match ()
  (ement-push-test--with
      '((override . [((enabled . :json-false) (actions . []))
                     ((enabled . t) (actions . ["notify"]))
                     ((enabled . t) (actions . []))]))
    (should (ement-push-notify-p (ement-push-actions event room session)))))

(ert-deftest ement-push-content-before-room-before-sender ()
  (ement-push-test--with
      '((content . [((enabled . t) (pattern . "hello") (actions . ["notify"]))])
        (room . [((enabled . t) (rule_id . "!room:example.org") (actions . []))])
        (sender . [((enabled . t) (rule_id . "@sender:example.org") (actions . ["notify"]))]))
    (should (ement-push-notify-p (ement-push-actions event room session)))
    (setf (ement-event-content event) '((body . "ordinary")))
    (should-not (ement-push-notify-p (ement-push-actions event room session)))
    (setf (ement-room-id room) "!other:example.org")
    (should (ement-push-notify-p (ement-push-actions event room session)))))

(ert-deftest ement-push-unknown-condition-does-not-match ()
  (ement-push-test--with
      '((override . [((enabled . t) (conditions . [((kind . "future.condition"))])
                      (actions . ["notify"]))]))
    (should-not (ement-push-actions event room session))))

(ert-deftest ement-push-all-conditions-required ()
  (ement-push-test--with
      '((override . [((enabled . t)
                      (conditions . [((kind . "event_match") (key . "type") (pattern . "m.room.message"))
                                     ((kind . "event_match") (key . "content.body") (pattern . "missing"))])
                      (actions . ["notify"]))]))
    (should-not (ement-push-actions event room session))))

(ert-deftest ement-push-uses-latest-account-rules ()
  (ement-push-test--with '((override . [((enabled . t) (actions . ["notify"]))]))
    (setf (ement-session-account-data session)
          (append (ement-push-test--rules '((override . [((enabled . t) (actions . []))])))
                  (ement-session-account-data session)))
    (should-not (ement-push-notify-p (ement-push-actions event room session)))))

(ert-deftest ement-push-self-and-missing-rules-stay-quiet ()
  (ement-push-test--with nil
    (should-not (ement-push-actions event room session))
    (setf (ement-session-account-data session)
          (ement-push-test--rules '((underride . [((enabled . t) (actions . ["notify"]))]))))
    (setf (ement-event-sender event) (ement-session-user session))
    (should-not (ement-push-actions event room session))))

(ert-deftest ement-push-globs-and-ascii-word-boundaries ()
  (dolist (case '(("ex*ple" "An exciting triple-whammy" t t)
                  ("h?llo" "HELLO" nil t)
                  ("*" "first\nsecond" nil t)
                  ("nixpkgs" "NIXPKGS." t t)
                  ("nixpkgs" "nixpkgsExtra" t nil)
                  ("nixpkgs" "x_nixpkgs" t nil)
                  ("nixpkgs" "中文nixpkgs中文" t t)
                  ("[ab]" "a" nil nil)
                  ("[ab]" "[ab]" nil t)
                  ("*" nil nil nil)))
    (should (eq (not (null (ement-push--match (nth 0 case) (nth 1 case) (nth 2 case))))
                (nth 3 case)))))

(ert-deftest ement-push-path-escaping-and-null-vs-missing ()
  (let ((object (json-parse-string
                 "{\"content\":{\"m.mentions\":{\"room\":true},\"nullable\":null,\"false\":false}}"
                 :object-type 'alist :null-object nil :false-object :json-false)))
    (should (eq t (ement-push--get object "content.m\\.mentions.room")))
    (should (equal (ement-push--path "a.b\\\\c.d\\xf") '("a" "b\\c" "d\\xf")))
    (should-not (ement-push--get object "content.nullable"))
    (should (eq ement-push--missing (ement-push--get object "content.absent")))
    (should (ement-push--condition-p '((kind . "event_property_is") (key . "content.nullable") (value)) object nil nil))
    (should-not (ement-push--condition-p '((kind . "event_property_is") (key . "content.absent") (value)) object nil nil))
    (should-not (ement-push--condition-p '((kind . "event_property_is") (key . "content.false") (value . t)) object nil nil))))

(ert-deftest ement-push-structured-mentions-suppress-legacy-rules ()
  (ement-push-test--with
      '((override . [((enabled . t) (rule_id . ".m.rule.is_user_mention")
                      (conditions . [((kind . "event_property_contains")
                                      (key . "content.m\\.mentions.user_ids") (value . "@me:example.org"))])
                      (actions . ["notify" ((set_tweak . "highlight"))]))
                     ((enabled . t) (rule_id . ".m.rule.contains_display_name")
                      (actions . ["notify"]))]))
    (setf (ement-event-content event) '((body . "hello") (m.mentions)))
    (should-not (ement-push-actions event room session))
    (setf (ement-event-content event)
          '((body . "hello") (m.mentions (user_ids . ["@me:example.org"]))))
    (should (ement-push-highlight-p (ement-push-actions event room session)))))

(ert-deftest ement-push-count-and-notification-permission ()
  (ement-push-test--with nil
    (let ((object (ement-push--event event room)))
      (should (ement-push--condition-p '((kind . "room_member_count") (is . "<=2")) object room session))
      (should-not (ement-push--condition-p '((kind . "room_member_count") (is . ">2")) object room session))
      (should-not (ement-push--condition-p '((kind . "sender_notification_permission") (key . "room")) object room session))
      (setf (ement-room-state room)
            (list (make-ement-event :type "m.room.power_levels" :state-key ""
                    :content '((users (@sender:example.org . 60)) (notifications (room . 70))))))
      (should-not (ement-push--condition-p '((kind . "sender_notification_permission") (key . "room")) object room session))
      (setf (ement-event-content (car (ement-room-state room))) '((users_default . 60)))
      (should (ement-push--condition-p '((kind . "sender_notification_permission") (key . "room")) object room session)))))

(ert-deftest ement-push-highlight-is-independent-of-notify ()
  (should (ement-push-notify-p ["notify" ((set_tweak . "highlight") (value . :json-false))]))
  (should-not (ement-push-highlight-p ["notify"]))
  (should-not (ement-push-highlight-p ["notify" ((set_tweak . "highlight") (value . :json-false))]))
  (should (ement-push-highlight-p ["notify" ((set_tweak . "highlight"))]))
  (should-not (ement-push-highlight-p ["dont_notify" ((set_tweak . "highlight"))])))

(ert-deftest ement-notify-does-not-use-room-count-or-buffer-as-event-rule ()
  (ement-push-test--with '((room . [((enabled . t) (rule_id . "!room:example.org") (actions . []))]))
    (let ((buffer (get-buffer-create " *ement-push-test*")) (ement-notify-dbus-p t) calls)
      (unwind-protect
          (progn
            (setf (ement-room-unread-notifications room) '((notification_count . 99)))
            (setf (ement-room-local room) `((buffer . ,buffer)))
            (cl-letf (((symbol-function 'ement-notify--notifications-notify) (lambda (&rest _) (push 'desktop calls)))
                      ((symbol-function 'ement-notify--log-to-buffer) (lambda (&rest _) (push 'log calls)))
                      ((symbol-function 'ement-notify--mark-frame-urgent) (lambda (&rest _) (push 'urgent calls))))
              (ement-notify event room session)
              (should-not calls)
              (setf (ement-session-account-data session)
                    (ement-push-test--rules '((content . [((enabled . t) (pattern . "hello") (actions . ["notify"]))]))))
              (ement-notify event room session)
              (should (equal calls '(log desktop)))
              (setq calls nil)
              (setf (ement-session-has-synced-p session) nil)
              (ement-notify event room session)
              (should-not calls)))
        (kill-buffer buffer)))))

(ert-deftest ement-push-display-name-is-literal-and-keyed-membership-count ()
  (ement-push-test--with nil
    (setf (ement-event-content event) '((body . "Hello A*B!")))
    (cl-letf (((symbol-function 'ement--user-displayname-in) (lambda (&rest _) "A*B")))
      (should (ement-push--condition-p '((kind . "contains_display_name"))
                                      (ement-push--event event room) room session))
      (setf (ement-event-content event) '((body . "Hello AxB!")))
      (should-not (ement-push--condition-p '((kind . "contains_display_name"))
                                          (ement-push--event event room) room session)))
    (setf (ement-room-summary room) nil)
    (puthash "@me:example.org" (ement-session-user session) (ement-room-members room))
    (should-not (ement-push--condition-p '((kind . "room_member_count") (is . "1"))
                                        (ement-push--event event room) room session))))

(ert-deftest ement-push-invite-state-key-and-suppress-edits ()
  (ement-push-test--with
      '((override . [((enabled . t)
                      (conditions . [((kind . "event_property_is")
                                      (key . "content.m\\.relates_to.rel_type") (value . "m.replace"))])
                      (actions . []))
                     ((enabled . t)
                      (conditions . [((kind . "event_match") (key . "type") (pattern . "m.room.member"))
                                     ((kind . "event_match") (key . "state_key") (pattern . "@me:example.org"))
                                     ((kind . "event_match") (key . "content.membership") (pattern . "invite"))])
                      (actions . ["notify"]))])
        (underride . [((enabled . t) (actions . ["notify"]))]))
    (setf (ement-event-content event) '((body . "hello") (m.relates_to (rel_type . "m.replace"))))
    (should-not (ement-push-notify-p (ement-push-actions event room session)))
    (setf (ement-event-type event) "m.room.member"
          (ement-event-state-key event) "@me:example.org"
          (ement-event-content event) '((membership . "invite")))
    (should (ement-push-notify-p (ement-push-actions event room session)))))
