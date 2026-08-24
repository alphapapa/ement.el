;;; ement-search.el --- Search rooms' messages       -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Free Software Foundation, Inc.

;; Author: Ben H. W. <foss@bhw.name>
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

;; This library searches rooms' messages with Matrix's "/search" endpoint,
;; which searches server-side across the rooms a user has joined, over their
;; whole history.  It differs from `ement-room-occur', which filters the
;; events a single room buffer happens to have retrieved already, and from
;; `ement-directory-search', which searches a server's directory of rooms
;; rather than any messages in them.

;; Results are displayed in a buffer like the notifications one: each event
;; is labeled with the room it is in, and RET jumps to it there.  They are
;; displayed newest-first, because in a search the most recent match is
;; usually the interesting one.

;;; Code:

;;;; Requirements

(require 'cl-lib)
(require 'ewoc)
(require 'json)
(require 'map)
(require 'subr-x)

(require 'ement-lib)
(require 'ement-room)
(require 'ement-notifications)

;;;; Customization

(defgroup ement-search nil
  "Search rooms' messages."
  :group 'ement)

(defcustom ement-search-batch-size 100
  "Number of matching events to display at a time.
Display more with command `ement-search-more'.  Note that this is not
the number of events requested from the server, which decides that for
itself: it is how many of them are displayed per batch."
  :type 'integer)

;;;; Variables

(defvar ement-search-history nil
  "Minibuffer history for `ement-search'.")

(defvar-local ement-search-etc nil
  "Alist storing information in `ement-search' buffers.
Keys include `session', `term' and `rooms' (the arguments the buffer's
search was made with), `count' (the total number of matches the server
reports), `next-batch' (the server's paging token), `loading' (non-nil
while a request is in flight), `pending' (matches received but not yet
displayed, as (ROOM-ID . EVENT) cons cells), `shown' (how many have been
displayed), and `seen' (a hash table of displayed events' IDs).")

(defvar ement-search-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "+") #'ement-search-more)
    (define-key map (kbd "g") #'revert-buffer)
    map)
  "Map for Ement search buffers.")

;;;; Mode

(define-derived-mode ement-search-mode ement-notifications-mode "Ement-Search"
  "Major mode for `ement-search' results."
  (setq-local ement-room-newest-first t
              ;; The inherited function would record a bookmark under this
              ;; buffer's name that reopens the notifications buffer.
              bookmark-make-record-function #'bookmark-make-record-default))

;;;; Commands

;;;###autoload
(cl-defun ement-search (term &key (session (ement-complete-session)) rooms)
  "Search for messages matching TERM on SESSION.
The search is made by the server, across the rooms the user has joined,
over their whole history; compare `ement-room-occur', which searches the
events a room buffer has already retrieved.

ROOMS may be a list of room IDs to limit the search to; interactively,
with a prefix argument, the search is limited to the current buffer's
room.

Matches are displayed newest-first, under date headers and labeled with
their rooms, in an `ement-search-mode' buffer."
  (interactive
   (let* ((session (ement-complete-session :prompt "Search on session: "))
          (term (read-string "Search for messages matching: " nil
                             'ement-search-history))
          (rooms (when (and current-prefix-arg ement-room)
                   (list (ement-room-id ement-room)))))
     (list term :session session :rooms rooms)))
  (when (string-empty-p (string-trim term))
    (user-error "Ement: Empty search term"))
  (let ((buffer (ement-search--buffer (format "*Ement Search: %s*" term)
                                      session term rooms)))
    (ement-search--fetch buffer)
    (ement-message "Searching %s for %S..."
                   (if rooms "one room" "all rooms") term)
    (pop-to-buffer buffer)))

(defun ement-search-more ()
  "Display more matches in an `ement-search' buffer.
Displays matches already received, and requests more from the server
when they run out."
  (interactive)
  (unless (derived-mode-p 'ement-search-mode)
    (user-error "Not in an Ement search buffer"))
  (pcase-let (((map term pending next-batch loading) ement-search-etc))
    (cond (pending (ement-search--display))
          (loading (ement-message "Already loading more matches..."))
          (next-batch (ement-search--fetch (current-buffer))
                      (ement-message "Loading more matches for %S..." term))
          (t (ement-message "No more matches for %S" term)))))

;;;; Functions

(defun ement-search--buffer (name session term rooms)
  "Return buffer named NAME, prepared for a search of TERM.
SESSION and ROOMS are recorded for paging and reverting.  Any existing
buffer of that name is reset."
  (with-current-buffer (get-buffer-create name)
    ;; `ement-room-mode' erases the buffer and makes a new EWOC, so
    ;; re-invoking the mode is how a repeated search starts over.
    (ement-search-mode)
    (setq-local ement-session session)
    (setq-local revert-buffer-function
                (lambda (&rest _ignore)
                  (ement-search term :session session :rooms rooms)))
    (setf ement-search-etc
          (ement-alist 'session session 'term term 'rooms rooms
                       'count nil 'next-batch nil 'loading nil 'pending nil
                       'shown 0 'seen (make-hash-table :test #'equal)))
    (ement-search--update-header)
    (current-buffer)))

(defun ement-search--data (term rooms next-batch)
  "Return JSON-encoded search data for TERM.
ROOMS may be a list of room IDs to limit the search to.  NEXT-BATCH may
be a paging token from a previous response."
  ;; See <https://spec.matrix.org/latest/client-server-api/#post_matrixclientv3search>.
  (json-encode
   (ement-alist
    "search_categories"
    (ement-alist
     "room_events"
     (append (ement-alist "search_term" term
                          "order_by" "recent"
                          "event_context" (ement-alist "before_limit" 0
                                                       "after_limit" 0
                                                       "include_profile" t))
             (when rooms
               (ement-alist "filter" (ement-alist "rooms" rooms)))
             (when next-batch
               (ement-alist "next_batch" next-batch)))))))

(defun ement-search--fetch (buffer)
  "Request the next batch of results for the search in BUFFER."
  (pcase-let (((map session term rooms next-batch)
               (buffer-local-value 'ement-search-etc buffer)))
    (with-current-buffer buffer
      (setf (alist-get 'loading ement-search-etc) t)
      (ement-search--update-header))
    (ement-api session "search" :method 'post
      :data (ement-search--data term rooms next-batch)
      :then (lambda (data) (ement-search--callback buffer data))
      :else (lambda (plz-error)
              (when (buffer-live-p buffer)
                (with-current-buffer buffer
                  (setf (alist-get 'loading ement-search-etc) nil)
                  (ement-search--update-header)))
              ;; Not every server implements the endpoint: Conduit-derived
              ;; ones answer M_UNRECOGNIZED, and Synapse can be built
              ;; without a search index.
              (ement-api-error plz-error)))))

(defun ement-search--callback (buffer data)
  "Handle search response DATA for BUFFER."
  (declare (function ement--make-event "ement"))
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (pcase-let* (((map ('search_categories
                          (map ('room_events (map count results next_batch)))))
                    data)
                   (matches (cl-loop for result being the elements of results
                                     for event = (map-elt result 'result)
                                     when event
                                     collect (cons (map-elt event 'room_id)
                                                   (ement--make-event event)))))
        (setf (alist-get 'loading ement-search-etc) nil
              (alist-get 'count ement-search-etc) count
              ;; Some servers return a token that never changes once the
              ;; results are exhausted, so paging on it would never end.  A
              ;; batch that adds nothing, or that leaves the token where it
              ;; was, is the last one.  (This `setf' is sequential, so the
              ;; comparison still sees the previous token.)
              (alist-get 'next-batch ement-search-etc)
              (and matches
                   (not (equal next_batch (alist-get 'next-batch ement-search-etc)))
                   next_batch)
              (alist-get 'pending ement-search-etc)
              (append (alist-get 'pending ement-search-etc) matches))
        (ement-search--display)))))

(defun ement-search--display ()
  "Display the next batch of pending matches in the current buffer."
  (pcase-let* (((map session seen) ement-search-etc)
               (pending (alist-get 'pending ement-search-etc))
               (batch (cl-loop repeat ement-search-batch-size
                               for match in pending collect match))
               (rooms (ement-session-rooms session))
               (firstp (zerop (alist-get 'shown ement-search-etc)))
               (absent 0))
    (setf (alist-get 'pending ement-search-etc) (nthcdr (length batch) pending))
    (pcase-dolist (`(,room-id . ,event) batch)
      (cond
       ;; Batches from the server may overlap.
       ((gethash (ement-event-id event) seen))
       ((not (cl-find room-id rooms :key #'ement-room-id :test #'equal))
        ;; A room the session has left or never joined: it has no room
        ;; struct with which to display the event.
        (cl-incf absent))
       (t
        (puthash (ement-event-id event) t seen)
        (cl-incf (alist-get 'shown ement-search-etc))
        (ement-notifications-log-event-to-buffer
         session room-id event :buffer-name (buffer-name)))))
    (ement-search--insert-date-headers)
    (ement-search--update-header)
    (when firstp
      ;; Events are inserted at or above the window's point, which pushes it
      ;; down the buffer; the newest match is the one to be looking at.
      (goto-char (point-min))
      (dolist (window (get-buffer-window-list (current-buffer) nil t))
        (set-window-start window (point-min))
        (set-window-point window (point-min))))
    (unless (zerop absent)
      (ement-message "Omitted %s match(es) in rooms not in this session"
                     absent))))

(defun ement-search--insert-date-headers ()
  "Insert a date header above each run of same-day events.
`ement-room--insert-ts-headers' inserts nothing into a newest-first
buffer, because it only inserts a header where the following event is
later than the preceding one.  Existing headers are removed first,
because a later batch may insert events between them."
  (let ((ewoc ement-ewoc)
        (inhibit-read-only t)
        (ement-room-timestamp-header-format
         ement-room-timestamp-header-with-date-format)
        (previous-day nil)
        (node nil))
    (ewoc-filter ewoc (lambda (data) (not (eq 'ts (car-safe data)))))
    (setf node (ewoc-nth ewoc 0))
    (while node
      (let ((data (ewoc-data node)))
        (when (ement-event-p data)
          ;; NOTE: Matrix timestamps are in milliseconds.
          (let* ((seconds (/ (ement-event-origin-server-ts data) 1000))
                 (day (time-to-days seconds)))
            (unless (eql day previous-day)
              (setf previous-day day)
              (with-silent-modifications
                (ewoc-enter-before ewoc node (list 'ts seconds)))))))
      (setf node (ewoc-next ewoc node)))))

(defun ement-search--update-header ()
  "Update the header line of the current search buffer."
  (pcase-let (((map term count shown pending next-batch loading) ement-search-etc))
    (setf header-line-format
          (concat (format "Ement search: %s" term)
                  (format "  %s shown" shown)
                  (when count
                    (format " of %s" count))
                  (cond (loading "  (loading...)")
                        ((or pending next-batch)
                         (substitute-command-keys
                          "  (\\[ement-search-more] for more)")))))))

;;; Footer

(provide 'ement-search)

;;; ement-search.el ends here
