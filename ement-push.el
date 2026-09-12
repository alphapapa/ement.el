;;; ement-push.el --- Evaluate Matrix push rules  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Dzming Li

;; Author: Dzming Li <i@dzming.li>
;; Maintainer: Adam Porter <adam@alphapapa.net>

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

;; Evaluate the account's m.push_rules for individual events.  Room unread
;; counters describe a whole room, not the notification actions for an event.
;; https://spec.matrix.org/v1.16/client-server-api/#push-rules

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'ement-lib)

(defconst ement-push--missing 'ement-push--missing
  "Sentinel distinguishing a missing property from JSON null.")

(defun ement-push--path (key)
  "Split dot-separated KEY, unescaping only literal dots and backslashes."
  (let ((i 0) part parts)
    (while (< i (length key))
      (let ((char (aref key i)))
        (cond
         ((and (= char ?\\) (< (1+ i) (length key))
               (memq (aref key (1+ i)) '(?. ?\\)))
          (push (aref key (cl-incf i)) part))
         ((= char ?.)
          (push (concat (nreverse part)) parts)
          (setq part nil))
         (t (push char part))))
      (cl-incf i))
    (nreverse (cons (concat (nreverse part)) parts))))

(defun ement-push--get (object key)
  "Get dot-separated KEY from alist OBJECT, preserving missing values."
  (if (not (stringp key)) ement-push--missing
    (dolist (part (ement-push--path key) object)
      (setq object
            (if (listp object)
                (let ((entry (or (assoc part object)
                                 (assq (intern-soft part) object))))
                  (if entry (cdr entry) ement-push--missing))
              ement-push--missing)))))

(defun ement-push--glob-regexp (pattern)
  "Convert Matrix glob PATTERN, where only * and ? are special, to a regexp."
  (mapconcat (lambda (char)
               (pcase char
                 (?* "\\(?:.\\|\n\\)*")
                 (?? "\\(?:.\\|\n\\)")
                 (_ (regexp-quote (char-to-string char)))))
             pattern ""))

(defun ement-push--match (pattern value &optional words literal)
  "Match PATTERN against string VALUE, optionally at WORDS boundaries.
LITERAL treats PATTERN as a literal display name instead of a glob."
  (when (and (stringp pattern) (stringp value))
    (let* ((case-fold-search t)
           (regexp (if literal (regexp-quote pattern)
                     (ement-push--glob-regexp pattern))))
      (string-match-p
       (if words
           (concat "\\(?:\\`\\|[^A-Za-z0-9_]\\)" regexp
                   "\\(?:\\'\\|[^A-Za-z0-9_]\\)")
         (concat "\\`" regexp "\\'"))
       value))))

(defun ement-push--scalar-p (value)
  "Return non-nil for a canonical JSON scalar VALUE as decoded by Ement."
  (or (stringp value) (memq value '(t nil :json-false))
      (and (integerp value) (<= (- 1 (expt 2 53)) value (1- (expt 2 53))))))

(defun ement-push--event (event room)
  "Represent EVENT in ROOM as the JSON fields used by push conditions."
  (append `((content . ,(ement-event-content event))
            (room_id . ,(ement-room-id room))
            (sender . ,(when (ement-event-sender event)
                         (ement-user-id (ement-event-sender event))))
            (type . ,(ement-event-type event))
            (event_id . ,(ement-event-id event))
            (origin_server_ts . ,(ement-event-origin-server-ts event))
            (unsigned . ,(ement-event-unsigned event)))
          (when (ement-event-state-key event)
            `((state_key . ,(ement-event-state-key event))))))

(defun ement-push--power-levels (room)
  "Return the latest power-level event content known for ROOM."
  (let (latest)
    (dolist (event (append (ement-room-state room) (ement-room-timeline room)))
      (when (and (equal (ement-event-type event) "m.room.power_levels")
                 (equal (ement-event-state-key event) "")
                 (or (null latest)
                     (> (or (ement-event-origin-server-ts event) 0)
                        (or (ement-event-origin-server-ts latest) 0))))
        (setq latest event)))
    (when latest (ement-event-content latest))))

(defun ement-push--condition-p (condition object room session)
  "Evaluate CONDITION against event OBJECT, ROOM, and SESSION."
  (let* ((key (alist-get 'key condition))
         (value (ement-push--get object key))
         (expected (alist-get 'value condition)))
    (pcase (alist-get 'kind condition)
      ("event_match"
       (ement-push--match (alist-get 'pattern condition) value
                          (equal key "content.body")))
      ("event_property_is"
       (and (assq 'value condition) (ement-push--scalar-p expected)
            (ement-push--scalar-p value) (equal value expected)))
      ("event_property_contains"
       (and (assq 'value condition) (ement-push--scalar-p expected)
            (vectorp value) (seq-contains-p value expected #'equal)))
      ("contains_display_name"
       (let ((name (ement--user-displayname-in room (ement-session-user session))))
         (and (stringp name) (not (equal name ""))
              (ement-push--match name (ement-push--get object "content.body") t t))))
      ("room_member_count"
       ;; The member hash can be incomplete with lazy member loading.
       (let ((count (alist-get 'm.joined_member_count (ement-room-summary room)))
             (test (alist-get 'is condition)))
         (and (integerp count) (stringp test)
              (string-match "\\`\\(==\\|<=\\|>=\\|<\\|>\\)?\\([0-9]+\\)\\'" test)
              (funcall (pcase (match-string 1 test)
                         ("<" #'<) (">" #'>) ("<=" #'<=) (">=" #'>=) (_ #'=))
                       count (string-to-number (match-string 2 test))))))
      ("sender_notification_permission"
       (let* ((levels (ement-push--power-levels room))
              (sender (alist-get 'sender object))
              (users (alist-get 'users levels))
              (sender-level (or (cdr (assoc sender users))
                                (cdr (assq (and sender (intern-soft sender)) users))
                                (alist-get 'users_default levels) 0))
              (notifications (alist-get 'notifications levels))
              (required (or (cdr (assoc key notifications))
                            (cdr (assq (and (stringp key) (intern-soft key)) notifications)) 50)))
         (and (stringp key) (stringp sender)
              (numberp sender-level) (numberp required) (>= sender-level required))))
      (_ nil))))

(defun ement-push--rule-p (rule kind object room session)
  "Return non-nil if RULE of KIND matches OBJECT in ROOM on SESSION."
  (and (eq t (alist-get 'enabled rule))
       ;; Structured mentions suppress these legacy rules, even when empty.
       (not (and (assq 'm.mentions (alist-get 'content object))
                 (member (alist-get 'rule_id rule)
                         '(".m.rule.contains_display_name" ".m.rule.contains_user_name"
                           ".m.rule.roomnotif"))))
       (pcase kind
         ('room (equal (alist-get 'rule_id rule) (ement-room-id room)))
         ('sender (equal (alist-get 'rule_id rule) (alist-get 'sender object)))
         ('content (ement-push--match (alist-get 'pattern rule)
                                      (ement-push--get object "content.body") t))
         ((or 'override 'underride)
          (seq-every-p (lambda (condition)
                        (ement-push--condition-p condition object room session))
                      (alist-get 'conditions rule))))))

(defun ement-push-actions (event room session)
  "Return the first matching push rule's actions for EVENT in ROOM on SESSION.
Use the latest account m.push_rules, preserving server-supplied priority.
An empty action list, no matching rule, or missing account rules means no
notification.  Events sent by the session user never generate notifications."
  (unless (and (ement-event-sender event)
               (equal (ement-user-id (ement-event-sender event))
                      (ement-user-id (ement-session-user session))))
    (let* ((data (seq-find (lambda (entry)
                             (equal (alist-get 'type entry) "m.push_rules"))
                           (ement-session-account-data session)))
           (rules (alist-get 'global (alist-get 'content data)))
           (object (ement-push--event event room)))
      (catch 'matched
        (dolist (kind '(override content room sender underride))
          (seq-doseq (rule (alist-get kind rules))
            (when (ement-push--rule-p rule kind object room session)
              (throw 'matched (alist-get 'actions rule)))))))))

(defun ement-push-notify-p (actions)
  "Return non-nil if ACTIONS requests a notification."
  (seq-contains-p actions "notify" #'equal))

(defun ement-push-highlight-p (actions)
  "Return non-nil if ACTIONS requests a highlighted notification."
  (and (ement-push-notify-p actions)
       (seq-some (lambda (action)
                   (and (listp action)
                        (equal (alist-get 'set_tweak action) "highlight")
                        (if (assq 'value action) (eq t (alist-get 'value action)) t)))
                 actions)))

(provide 'ement-push)
;;; ement-push.el ends here
