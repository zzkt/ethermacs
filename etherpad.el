;;; etherpad.el --- Collaborative editing via Etherpad -*- coding: utf-8; lexical-binding: t -*-

;; Copyright © 2020 FoAM
;; Author: nik gaffney <nik@fo.am>
;; Created: 2020-08-08
;; Version: 1.0.6
;; Package-Requires: ((emacs "29.1") (websocket "1.12"))
;; Keywords: comm, etherpad, collaborative editing
;; URL: https://codeberg.org/zzkt/ethermacs

;; This file is not part of GNU Emacs.
;; SPDX-License-Identifier: EUPL-1.2

;;; Commentary:

;; Etherpad is a highly customizable Open Source online editor providing
;; collaborative editing in really real-time.
;;
;; This package enables collaborative real-time editing of Etherpad pads
;; from the comfort of an Emacs buffer
;;
;;   M-x etherpad-connect RET

;;; Code:

(require 'url-handlers)
(require 'url-parse)
(require 'url-util)
(require 'websocket)
(require 'subr-x)
(require 'cl-lib)
(require 'json)
(require 'base64)
(require 'image)

;;; Customization

(defgroup etherpad nil
  "Collaborative editing via Etherpad."
  :group 'external)

(defcustom etherpad-default-server "https://example.org"
  "Default Etherpad server URL."
  :type 'string :group 'etherpad)

(defcustom etherpad-author-name nil
  "Display name to use when editing.
Set to nil to prompt at connect time."
  :type '(choice (string :tag "Name")
                 (const :tag "Prompt each time" nil))
  :group 'etherpad)

(defcustom etherpad-debug nil
  "When non-nil, log protocol and changeset details to *Messages*."
  :type 'boolean :group 'etherpad)

(defcustom etherpad-debug-cs nil
  "When non-nil, log changeset strings sent to the server."
  :type 'boolean :group 'etherpad)

(defcustom etherpad-author-colors t
  "When non-nil, identify author by colour."
  :type 'boolean :group 'etherpad)

(defcustom etherpad-list-bullet "•"
  "String shown for unordered Etherpad list items.
Indentation is added separately according to the list level."
  :type 'string :group 'etherpad)

(defcustom etherpad--list-indent-width 2
  "Number of spaces per list indentation level."
  :type 'number :group 'etherpad)

(defcustom etherpad-auto-normalize-lists t
  "When non-nil, convert list-like lines while typing."
  :type 'boolean :group 'etherpad)

(defcustom etherpad-display-images t
  "When non-nil, render Etherpad image attributes in the buffer."
  :type 'boolean :group 'etherpad)

(defcustom etherpad-display-remote-images nil
  "When non-nil, fetch remote images referenced by a pad.
Data-URI images are always available when `etherpad-display-images' is non-nil."
  :type 'boolean :group 'etherpad)

(defcustom etherpad-image-max-width 800
  "Maximum displayed image width in pixels, or nil for no limit."
  :type '(choice (const :tag "No limit" nil)
                 (integer :tag "Pixels"))
  :group 'etherpad)

(defcustom etherpad-image-max-height nil
  "Maximum displayed image height in pixels, or nil for no limit."
  :type '(choice (const :tag "No limit" nil)
                 (integer :tag "Pixels"))
  :group 'etherpad)

(defcustom etherpad-image-max-bytes 10485760
  "Largest image source accepted, in bytes."
  :type 'integer :group 'etherpad)

(defcustom etherpad-image-cache-size 64
  "Maximum number of images kept in the decoded image cache.
Least recently used images are evicted first. Set to nil for no limit."
  :type '(choice (const :tag "Unlimited" nil) integer)
  :group 'etherpad)

(defcustom etherpad-reconnect-delay 2
  "Time (seconds) to wait before reconnecting after a disconnect.
Repeated failures use exponential backoff up to `etherpad-max-reconnect-delay'.
Set to nil to disable auto-reconnect."
  :type '(choice (const :tag "Disabled" nil)
                 (number :tag "Seconds"))
  :group 'etherpad)

(defcustom etherpad-max-reconnect-delay 60
  "Maximum delay (seconds) between auto-reconnect attempts."
  :type 'number :group 'etherpad)

(defcustom etherpad-connect-timeout 20
  "Time (seconds) without handshake data before closing the connection.
Set to nil to disable."
  :type '(choice (const :tag "Disabled" nil)
                 (number :tag "Seconds"))
  :group 'etherpad)

(defcustom etherpad-ack-timeout 10
  "Time (seconds) to wait for ACCEPT_COMMIT after sending a changeset.
If no response arrives the connection is closed and buffer resynced.
Set to nil to disable."
  :type '(choice (const :tag "Disabled" nil)
                 (number :tag "Seconds"))
  :group 'etherpad)

(defcustom etherpad-idle-batch-ms 100
  "Idle time (milliseconds) before sending a changeset."
  :type 'number :group 'etherpad)

(defcustom etherpad-max-batch-ms 2000
  "Maximum wait time (milliseconds) before sending a queued changeset."
  :type 'number :group 'etherpad)

(defcustom etherpad-fixed-commit-window nil
  "Batch outbound changesets with a fixed cadence.
This is a workaround for an upstream Etherpad bug triggered by a series
of rapid NEW_CHANGES. See https://github.com/ether/etherpad/pull/7773"
  :type 'boolean :group 'etherpad)

(defcustom etherpad-commit-window-time 100
  "Fixed outbound commit window time (milliseconds)."
  :type 'number :group 'etherpad)

;; TODO: prefer theme colours
(defcustom etherpad-user-color-palette
  '("goldenrod" "DodgerBlue" "chocolate" "forest green" "magenta"
    "dark orange" "purple" "dark cyan" "tomato" "MediumVioletRed"
    "RoyalBlue" "DarkGoldenrod" "SeaGreen" "DeepPink" "SandyBrown"
    "MediumSlateBlue" "Coral" "DarkKhaki" "CadetBlue" "IndianRed")
  "Color palette for author labels (X11 names)."
  :type '(repeat string) :group 'etherpad)


;;; Faces

(defface etherpad-heading-1-face
  '((t :inherit outline-1))
  "Etherpad level 1 heading."
  :group 'etherpad)

(defface etherpad-heading-2-face
  '((t :inherit outline-2))
  "Etherpad level 2 heading."
  :group 'etherpad)

(defface etherpad-heading-3-face
  '((t :inherit outline-3))
  "Etherpad level 3 heading."
  :group 'etherpad)

(defface etherpad-heading-4-face
  '((t :inherit outline-4))
  "Etherpad level 4 heading."
  :group 'etherpad)

(defface etherpad-heading-5-face
  '((t :inherit outline-5))
  "Etherpad level 5 heading."
  :group 'etherpad)

(defface etherpad-heading-6-face
  '((t :inherit outline-6))
  "Etherpad level 6 heading."
  :group 'etherpad)

(defun etherpad--heading-face (value)
  "Return the heading face for VALUE, or nil for an empty value."
  (when (and (stringp value) (not (string-empty-p value)))
    (let ((level (if (string-match "\\`[hH]?\\([1-6]\\)\\'" value)
                     (string-to-number (match-string 1 value))
                   1)))
      (intern (format "etherpad-heading-%d-face" level)))))


;;; Buffer-local state

(defvar-local etherpad--ws nil
  "WebSocket connection to the Etherpad server.")

(defvar-local etherpad--author-id nil
  "Assigned author ID.")

(defvar-local etherpad--author-name nil
  "Display name.")

(defvar-local etherpad--pad-id nil
  "Pad ID.")

(defvar-local etherpad--server-url nil
  "Server base URL.")

(defvar-local etherpad--rev nil
  "Current known revision number.")

(defvar-local etherpad--base-text nil
  "Text of the last acknowledged revision (used to build changesets).")

(defvar-local etherpad--apool nil
  "Attribute pool from the server (numToAttrib alist).")

(defvar-local etherpad--author-attrib-num nil
  "Attribute number of local author ID in the pool.")

(defvar-local etherpad--token nil
  "Client token for CLIENT_READY (t.<random>).")

(defvar-local etherpad--awaiting-ack nil
  "Flag for ACCEPT_COMMIT ack (Non-nil while waiting).")

(defvar-local etherpad--inflight-changeset nil
  "Changeset sent and awaiting ACCEPT_COMMIT.
NOTE: The changeset can still be transformed against interleaved remote changes,
and ACCEPT_COMMIT can change `etherpad--base-text' to the latest server text.")

(defvar-local etherpad--resync-preserve nil
  "When non-nil, the next CLIENT_VARS keeps local buffer text.")

(defvar-local etherpad--pending-attr-changes nil
  "Markers with locally changed list attributes.")

(defvar-local etherpad--inflight-attr-changes nil
  "Attribute-change markers included in in-flight changeset.")

(defvar etherpad--normalize-move-to nil
  "Line start to move point to after normalising a list prefix.")

(defvar etherpad--image-cache (make-hash-table :test #'equal)
  "Cache of image sources, `pending' or `failed'.")

(defvar etherpad--image-cache-order nil
  "Image sources in `etherpad--image-cache', most recently used first.")

(defvar-local etherpad--untagged-local-edits nil
  "Non-nil if local edits were made before an author ID was known.")

(defvar-local etherpad--users nil
  "Alist of (author-id . display-name).")

(defvar-local etherpad--user-colors nil
  "Alist of (author-id . color-name).")

(defvar-local etherpad--user-color-index 0
  "Index into `etherpad-user-color-palette' for the next new user.")

(defvar-local etherpad--color-palette nil
  "Server color palette from CLIENT_VARS (vector of hex strings).")

(defvar-local etherpad--server-colors nil
  "Alist of (author-id . hex-color) assigned by the server.")

(defvar-local etherpad--connecting nil
  "Non-nil during the initial connection handshake.")


;;; Times, timing and timers

;; The abundance of timers and locals may be useful for debugging
;; and/or working around connection and/or synchronisation issues.
;;
;; see: https://github.com/ether/etherpad/pull/7773

(defvar-local etherpad--send-timer nil
  "Idle timer for sending pending changesets.")

(defvar-local etherpad--max-batch-timer nil
  "Timer to batch changes during continuous typing.")

(defvar-local etherpad--commit-window-timer nil
  "Timer for the fixed-cadence outbound commit window.")

(defvar-local etherpad--commit-window-opened-at nil
  "Time when the current fixed commit window opened.")

(defvar-local etherpad--reject-retry-count 0
  "Exponential backoff counter for rejected USER_CHANGES.")

(defvar-local etherpad--stuck-reconnect-timer nil
  "Timer for a scheduled reconnect if changes are behind the server.")

(defvar-local etherpad--reconnect-timer nil
  "Timer for the next automatic reconnect attempt.")

(defvar-local etherpad--reconnect-attempts 0
  "Number of consecutive failed reconnect attempts.")

(defvar-local etherpad--ack-timer nil
  "Timer that runs when an ACCEPT_COMMIT does not arrive in time.")

(defvar-local etherpad--connect-timer nil
  "Timer that runs when a CLIENT_VARS handshake stalls.")

(defvar-local etherpad--handshake-progress nil
  "Time of the last bytes received during the handshake.")

(defun etherpad--clear-timer (timer-var)
  "Cancel and clear timer stored in TIMER-VAR."
  (when (timerp (symbol-value timer-var))
    (cancel-timer (symbol-value timer-var)))
  (set timer-var nil))

(defun etherpad--run-buffer-timer (timer-var delay fn &optional idle)
  "Call FN after DELAY seconds, optionally with an IDLE timer.
The timer is stored in TIMER-VAR and cleared before FN runs.
FN is skipped if the buffer is closed before timer elapses."
  (etherpad--clear-timer timer-var)
  (let* ((buf (current-buffer))
         (callback
          (lambda ()
            (when (buffer-live-p buf)
              (with-current-buffer buf
                (set timer-var nil)
                (funcall fn))))))
    (set timer-var
         (if idle
             (run-with-idle-timer delay nil callback)
           (run-with-timer delay nil callback)))))

(defun etherpad--start-ack-timer ()
  "Start an ACCEPT_COMMIT timeout for in-flight changeset."
  (etherpad--cancel-ack-timer)
  (when (and etherpad-ack-timeout
             (> etherpad-ack-timeout 0))
    (etherpad--run-buffer-timer
     'etherpad--ack-timer etherpad-ack-timeout
     (lambda ()
       (when (and etherpad--awaiting-ack (etherpad--live-p))
         (message "etherpad: no ACK after %ss; resyncing"
                  etherpad-ack-timeout)
         (etherpad--clear-inflight)
         (setq etherpad--resync-preserve t)
         (etherpad--close-socket etherpad--ws))))))

(defun etherpad--handshake-in-progress ()
  "Raw handshake data has arrived."
  (when etherpad--connecting
    (setq etherpad--handshake-progress (float-time))))

(defun etherpad--handshake-filter (ws original)
  "Return a process filter for WS that times progress, then calls ORIGINAL."
  (lambda (process output)
    (when (eq ws etherpad--ws)
      (etherpad--handshake-in-progress))
    (funcall original process output)))

(defun etherpad--install-handshake-progress-filter (ws)
  "Wrap the process filter for WS to record raw handshake progress."
  (when-let* ((process (websocket-conn ws))
              (original (process-filter process)))
    (set-process-filter process
                        (etherpad--handshake-filter ws original))))

;;; Large WebSocket frames
;;   - a pad's CLIENT_VARS includes every attribute used in the document
;;   - websocket.el concatenates entire in-flight buffer for each chunk
;;     (reassembly is quadratic based on the frame size)
;;   - chunks can be buffered and sent as complete frames to the library
;;     (reasembly is then linear)

(defvar etherpad-coalesce-websocket-input t
  "When non-nil, batch WebSocket input before the library parses it.")

(defvar etherpad--ws-input-buffers (make-hash-table :test #'eq)
  "Pending WebSocket input per connection, see `etherpad--ws-input'.")

(cl-defstruct (etherpad--ws-input (:constructor etherpad--ws-input-make))
  (chunks nil)  ;; received strings, newest first
  (total 0)
  (prefix ""))

(defun etherpad--ws-input-add (state text)
  "Append TEXT to the buffered WebSocket input STATE."
  (push text (etherpad--ws-input-chunks state))
  (cl-incf (etherpad--ws-input-total state) (length text))
  (let ((prefix (etherpad--ws-input-prefix state)))
    (when (< (length prefix) 16)
      (let ((combined (concat prefix text)))
        (setf (etherpad--ws-input-prefix state)
              (substring combined 0 (min 16 (length combined))))))))

(defun etherpad--ws-input-text (state)
  "Return all buffered input in STATE and empty it."
  (let ((text (apply #'concat (nreverse (etherpad--ws-input-chunks state)))))
    (setf (etherpad--ws-input-chunks state) nil
          (etherpad--ws-input-total state) 0
          (etherpad--ws-input-prefix state) "")
    text))

(defun etherpad--ws-frame-size (prefix)
  "Return the total byte length of the frame starting at PREFIX, or nil.
PREFIX holds at most the first 16 bytes of the frame."
  (when (>= (length prefix) 2)
    (let* ((second (aref prefix 1))
           (len (logand second #x7f))
           (header-len (cond ((< len 126) 2)
                             ((= len 126) 4)
                             (t 10)))
           (mask-len (if (/= 0 (logand second #x80)) 4 0)))
      (when (>= (length prefix) header-len)
        (+ header-len mask-len
           (cond ((< len 126) len)
                 ((= len 126)
                  (+ (* 256 (aref prefix 2)) (aref prefix 3)))
                 (t (let ((size 0))
                      (dotimes (i 8)
                        (setq size (+ (* size 256) (aref prefix (+ 2 i)))))
                      size))))))))

(defun etherpad--coalescing-filter (ws original)
  "Return a process filter for WS that hands complete frames to ORIGINAL."
  (lambda (process output)
    (if (not (eq 'open (websocket-ready-state ws)))
        (funcall original process output)
      (let ((state (or (gethash ws etherpad--ws-input-buffers)
                       (puthash ws (etherpad--ws-input-make)
                                etherpad--ws-input-buffers))))
        ;; A partial frame may already be held by the library.
        (let ((inflight (websocket-inflight-input ws)))
          (when (and inflight (> (length inflight) 0))
            (setf (websocket-inflight-input ws) nil)
            (setf (etherpad--ws-input-chunks state)
                  (append (etherpad--ws-input-chunks state) (list inflight)))
            (let ((combined (concat inflight (etherpad--ws-input-prefix state))))
              (setf (etherpad--ws-input-prefix state)
                    (substring combined 0 (min 16 (length combined)))))
            (cl-incf (etherpad--ws-input-total state) (length inflight))))
        (etherpad--ws-input-add state output)
        (let ((more t))
          (while (and more (eq 'open (websocket-ready-state ws)))
            (let* ((size (etherpad--ws-frame-size
                          (etherpad--ws-input-prefix state)))
                   (total (etherpad--ws-input-total state)))
              (cond
               ((and size (>= total size))
                (let* ((text (etherpad--ws-input-text state))
                       (frame (substring text 0 size))
                       (rest (substring text size)))
                  (unless (string-empty-p rest)
                    (etherpad--ws-input-add state rest))
                  (funcall original process frame)))
               ((and (null size) (> total 32))
                (funcall original process (etherpad--ws-input-text state))
                (setq more nil))
               (t (setq more nil))))))
        (when (= (etherpad--ws-input-total state) 0)
          (remhash ws etherpad--ws-input-buffers))))))

(defun etherpad--install-coalescing-filter (ws)
  "Wrap the process filter for WS to reassemble large frames linearly."
  (when (and etherpad-coalesce-websocket-input
             (fboundp 'websocket-ready-state)
             (fboundp 'websocket-inflight-input))
    (when-let* ((process (websocket-conn ws))
                (original (process-filter process)))
      (set-process-filter process (etherpad--coalescing-filter ws original)))))

;;; Connection check & handshake

(defun etherpad--check-connect-timer ()
  "Reschedule or close the connection based on handshake inactivity."
  (when (and etherpad--ws etherpad--connecting)
    (let ((idle (- (float-time) (or etherpad--handshake-progress 0))))
      (if (< idle etherpad-connect-timeout)
          (etherpad--run-buffer-timer
           'etherpad--connect-timer
           (max 0.1 (- etherpad-connect-timeout idle))
           #'etherpad--check-connect-timer)
        (message "etherpad: handshake stalled (no data for %ss); reconnecting"
                 etherpad-connect-timeout)
        (setq etherpad--connecting nil
              etherpad--resync-preserve t)
        (etherpad--stop-connecting-animation)
        (etherpad--close-socket etherpad--ws)))))

(defun etherpad--start-connect-timer ()
  "Start the CLIENT_VARS handshake inactivity timeout."
  (when (and etherpad-connect-timeout
             (> etherpad-connect-timeout 0))
    (setq etherpad--handshake-progress (float-time))
    (etherpad--run-buffer-timer
     'etherpad--connect-timer etherpad-connect-timeout
     #'etherpad--check-connect-timer)))

(defun etherpad--cancel-ack-timer ()
  "Cancel the pending ACCEPT_COMMIT timeout."
  (etherpad--clear-timer 'etherpad--ack-timer))

(defun etherpad--cancel-connect-timer ()
  "Cancel the pending CLIENT_VARS handshake timeout."
  (etherpad--clear-timer 'etherpad--connect-timer))

(defun etherpad--cancel-reconnect-timer ()
  "Cancel a scheduled automatic reconnect."
  (etherpad--clear-timer 'etherpad--reconnect-timer))

(defun etherpad--cancel-timers ()
  "Cancel all timers, clear any state."
  (mapc #'etherpad--clear-timer
        '(etherpad--send-timer
          etherpad--max-batch-timer
          etherpad--commit-window-timer
          etherpad--stuck-reconnect-timer
          etherpad--reconnect-timer
          etherpad--ack-timer
          etherpad--connect-timer))
  (setq etherpad--commit-window-opened-at nil)
  (etherpad--stop-connecting-animation))

;;; Connection status

(defvar-local etherpad--user-disconnected nil
  "Non-nil if disconnect was user initiated (no auto-reconnect).")

(defvar-local etherpad--connecting-animation-timer nil
  "Timer for the connecting animation.")

(defvar-local etherpad--connecting-frame 0
  "Current frame of the connecting animation.")

(defconst etherpad--connecting-spinner
  ["⠋" "⠙" "⠹" "⠸" "⠼" "⠴" "⠦" "⠧" "⠇" "⠏"]
  "Connecting animation frames.")

(defun etherpad--live-p ()
  "True when a WebSocket connection is open."
  (and etherpad--ws (websocket-openp etherpad--ws)))

(defun etherpad--connection-status ()
  "Return a short status string for the current pad."
  (cond
   (etherpad--connecting "connecting")
   ((etherpad--live-p) "connected")
   ((and etherpad--server-url etherpad--pad-id) "disconnected")
   (t "not connected")))

(defun etherpad--connection-status-label ()
  "Return the connection status formatted for the header or mode line."
  (format "[%s]" (etherpad--connection-status)))

(defun etherpad--set-status-header-line (&optional suffix)
  "Set the header line to the pad status, followed by SUFFIX."
  (setq-local header-line-format
              (format " %s  %s%s"
                      (or etherpad--pad-id "?")
                      (etherpad--connection-status-label)
                      (or suffix ""))))

(defun etherpad--close-socket (ws)
  "Close WS, ignoring errors."
  (when ws
    (remhash ws etherpad--ws-input-buffers))
  (condition-case nil
      (websocket-close ws)
    (error nil)))

(defun etherpad--in-buffer-later (buf delay fn)
  "Call FN with BUF current after DELAY seconds, if BUF is still live."
  (run-with-timer delay nil
                  (lambda ()
                    (when (buffer-live-p buf)
                      (with-current-buffer buf (funcall fn))))))

(defun etherpad--clear-inflight ()
  "Clear the changeset currently awaiting acknowledgement."
  (setq etherpad--awaiting-ack nil
        etherpad--inflight-changeset nil))

(defun etherpad--restore-inflight-attr-changes ()
  "Move any in-flight attribute changes back to the pending list."
  (when etherpad--inflight-attr-changes
    (setq etherpad--pending-attr-changes
          (append etherpad--inflight-attr-changes
                  etherpad--pending-attr-changes)
          etherpad--inflight-attr-changes nil)))

;;; Utils

(defun etherpad--base36-digit-p (c)
  "True if C is a base-36 digit (0-9 or a-z)."
  (or (<= ?0 c ?9) (<= ?a c ?z)))

(defun etherpad--from-base36 (str)
  "Convert lowercase base-36 string STR to an integer."
  (cl-loop with acc = 0
           for c across str
           do (setq acc (+ (* acc 36)
                           (cond ((<= ?0 c ?9) (- c ?0))
                                 ((<= ?a c ?z) (+ 10 (- c ?a)))
                                 (t 0))))
           finally return acc))

(defun etherpad--to-base36 (n)
  "Convert non-negative integer N to a lowercase base-36 string."
  (if (<= n 0)
      "0"
    (cl-loop with digits = "0123456789abcdefghijklmnopqrstuvwxyz"
             for m = n then (/ m 36)
             while (> m 0)
             collect (aref digits (mod m 36)) into acc
             finally return (apply #'string (nreverse acc)))))

(defun etherpad--ensure-trailing-newline (s)
  "Append a newline to string S if it doesn't already end with one."
  (cond ((string-empty-p s) "\n")
        ((string-suffix-p "\n" s) s)
        (t (concat s "\n"))))

(defun etherpad--count-newlines (s &optional start end)
  "Count newline characters in string S, optionally within START..END."
  (cl-count ?\n s :start (or start 0) :end end))


;;; URL parsing

(defun etherpad--parse-pad-url (url)
  "Parse URL into a (SERVER-BASE . PAD-ID) pair."
  (when etherpad-debug
    (message "etherpad-debug: parsing pad url from %S" url))
  (let* ((parsed (url-generic-parse-url (string-trim url)))
         (scheme (url-type parsed))
         (host (url-host parsed))
         (segments (split-string
                    (car (split-string (or (url-filename parsed) "") "[?#]"))
                    "/+" t))
         (n (length segments))
         (pad-id (and (> n 0) (url-unhex-string (nth (1- n) segments))))
         (prefix (and (> n 2)
                      (equal (nth (- n 2) segments) "p")
                      (concat "/" (string-join (cl-subseq segments 0 (- n 2))
                                               "/")))))
    (when etherpad-debug
      (message "etherpad-debug: parsed components: %S %S %S %S"
               scheme host segments pad-id))
    (unless (member scheme '("http" "https"))
      (user-error "Etherpad URL must be http or https"))
    (setf (url-filename parsed) (or prefix "")
          (url-target parsed) nil)
    (cons (url-recreate-url parsed) pad-id)))

(defun etherpad--pad-url (server pad-id)
  "Return the URL of pad PAD-ID on SERVER."
  (concat (string-trim-right server "/")
          "/p/"
          (url-hexify-string pad-id)))


;;; Connection animation

(defun etherpad--start-connecting-animation ()
  "Start a connecting animation in the header line."
  (etherpad--stop-connecting-animation)
  (let ((buf (current-buffer)))
    (setq etherpad--connecting-animation-timer
          (run-with-timer
           0.0 0.12
           (lambda ()
             (when (and (buffer-live-p buf)
                        (buffer-local-value 'etherpad--connecting buf))
               (with-current-buffer buf
                 (setq-local
                  header-line-format
                  (propertize
                   (format " %s  %s %s"
                           (or etherpad--pad-id "?")
                           (etherpad--connection-status-label)
                           (aref etherpad--connecting-spinner
                                 (mod etherpad--connecting-frame
                                      (length etherpad--connecting-spinner))))
                   'face 'header-line-highlight))
                 (cl-incf etherpad--connecting-frame)
                 (force-mode-line-update))))))))

(defun etherpad--stop-connecting-animation ()
  "Stop the connecting animation and reset frame counter."
  (when etherpad--connecting-animation-timer
    (cancel-timer etherpad--connecting-animation-timer)
    (setq etherpad--connecting-animation-timer nil))
  (setq etherpad--connecting-frame 0))


;;; Wire protocol

(defun etherpad--ws-url (base)
  "Build the Socket.IO WebSocket URL from BASE."
  (when etherpad-debug
    (message "etherpad-debug: opening WebSocket at %S" base))
  (let ((parsed (url-generic-parse-url (string-trim-right base "/"))))
    (setf (url-type parsed) (if (equal (url-type parsed) "https") "wss" "ws")
          (url-filename parsed)
          (concat (or (url-filename parsed) "")
                  "/socket.io/?EIO=4&transport=websocket"))
    (url-recreate-url parsed)))

(defun etherpad--send-eio-text (text)
  "Send raw TEXT via WebSocket.
Signal an error if the connection is not open (caller can resync)."
  (unless (etherpad--live-p)
    (error "etherpad: WebSocket is not connected"))
  (websocket-send-text etherpad--ws text))

(defun etherpad--send-sio (event payload)
  "Send a Socket.IO EVENT with PAYLOAD."
  (let ((json-array-type 'vector))
    (etherpad--send-eio-text
     (concat "42" (json-encode (vector event payload))))))

(defun etherpad--schedule-reconnect ()
  "Schedule an automatic reconnect with exponential backoff.
Does nothing if auto-reconnect is disabled, or a reconnect is pending."
  (unless (or (not etherpad-reconnect-delay)
              etherpad--user-disconnected
              (not etherpad--server-url)
              (not etherpad--pad-id)
              (not (buffer-live-p (current-buffer)))
              (timerp etherpad--reconnect-timer))
    (let* ((attempts etherpad--reconnect-attempts)
           (delay (min (float etherpad-max-reconnect-delay)
                       (* (float etherpad-reconnect-delay)
                          (expt 2 attempts))))
           (url (etherpad--pad-url etherpad--server-url etherpad--pad-id))
           (name etherpad--author-name))
      (setq etherpad--reconnect-attempts (1+ attempts))
      (etherpad--set-status-header-line
       (format "  reconnecting in %.1fs" delay))
      (message "etherpad: reconnecting in %.1fs (attempt %d)..."
               delay (1+ attempts))
      (etherpad--run-buffer-timer
       'etherpad--reconnect-timer delay
       (lambda ()
         (unless etherpad--user-disconnected
           (setq etherpad--resync-preserve t)
           (let ((etherpad-author-name (or name etherpad-author-name)))
             (etherpad-connect url))))))))

(defun etherpad--close-and-resync ()
  "Close the current WebSocket, preserving local text for resync."
  (setq etherpad--resync-preserve t)
  (if (etherpad--live-p)
      (etherpad--close-socket etherpad--ws)
    (setq etherpad--connecting nil)
    (etherpad--stop-connecting-animation)
    (etherpad--cancel-connect-timer)
    (etherpad--cancel-ack-timer)
    (etherpad--clear-inflight)
    (etherpad--schedule-reconnect)
    (unless (timerp etherpad--reconnect-timer)
      (etherpad--set-status-header-line))))

(defun etherpad--on-open (ws)
  "Handle opening WebSocket WS (wait for OPEN frame)."
  (when (eq ws etherpad--ws)
    (etherpad--install-handshake-progress-filter ws)
    (etherpad--install-coalescing-filter ws)
    (message "etherpad: WebSocket connected")))

(defun etherpad--on-error (ws kind err)
  "Handle a KIND of error ERR reported on connection WS."
  (message "etherpad: WebSocket %s error: %S" kind err)
  (when (eq ws etherpad--ws)
    (setq etherpad--resync-preserve t)
    (etherpad--close-socket ws)))

(defun etherpad--on-close (ws)
  "Handle closing WebSocket WS, reconnect with backoff."
  (when (eq ws etherpad--ws)
    (message "etherpad: WebSocket disconnected")
    (remhash ws etherpad--ws-input-buffers)
    (etherpad--cancel-timers)
    (setq etherpad--ws nil
          etherpad--connecting nil)
    (etherpad--clear-inflight)
    (cond (etherpad--user-disconnected
           (setq etherpad--user-disconnected nil)
           (etherpad--set-status-header-line))
          (t
           (setq etherpad--resync-preserve t)
           (etherpad--schedule-reconnect)
           (unless (timerp etherpad--reconnect-timer)
             (etherpad--set-status-header-line))))))

(defun etherpad--handle-eio-packet (packet)
  "Dispatch a complete Engine.IO PACKET."
  (when (and (stringp packet) (> (length packet) 0))
    (pcase (aref packet 0)
      (?0 (condition-case err
              (etherpad--on-eio-open
               (json-read-from-string (substring packet 1)))
            (error (message "etherpad: bad OPEN frame: %S" err)
                   (etherpad--close-and-resync))))
      (?1 (message "etherpad: server requested disconnect")
          (etherpad--close-and-resync))
      (?2 (condition-case err
              (etherpad--send-eio-text "3")
            (error (message "etherpad: pong failed: %S" err)
                   (etherpad--close-and-resync))))
      (?3 nil)
      (?4
       (let ((rest (substring packet 1)))
         (when (> (length rest) 0)
           (pcase (aref rest 0)
             (?0
              (message "etherpad: SIO CONNECT ack")
              (etherpad--in-buffer-later
               (current-buffer) 0.2
               #'etherpad--send-client-ready))
             (?1
              (message "etherpad: SIO disconnect")
              (etherpad--close-and-resync))
             (?2
              (condition-case err
                  (etherpad--handle-sio-frame (substring rest 1))
                (error (message "etherpad: SIO event error: %S" err)
                       (etherpad--resync-preserving-buffer))))
             (?3 nil)
             (?4
              (message "etherpad: SIO connect error: %s"
                       (substring rest 1))
              (etherpad--close-and-resync))
             (c (message "etherpad: unknown SIO type: %c" c))))))
      (c (message "etherpad: unknown EIO packet: %c" c)))))

(defun etherpad--on-message (ws frame)
  "Process incoming WebSocket FRAME on connection WS."
  (when (eq ws etherpad--ws)
    (condition-case err
        (let ((text (websocket-frame-text frame)))
          (when (stringp text)
            (dolist (packet (split-string text "\x1e"))
              (unless (string-empty-p packet)
                (etherpad--handle-eio-packet packet)))))
      (error
       (message "etherpad: protocol handler error: %S" err)
       (etherpad--resync-preserving-buffer)))))

(defun etherpad--on-eio-open (_data)
  "Handle the Engine.IO OPEN frame (open a Socket.IO connection)."
  (message "etherpad: Engine.IO open")
  (etherpad--send-eio-text "40"))

(defun etherpad--handle-sio-frame (json-str)
  "Handle a Socket.IO EVENT frame JSON-STR in the form [event, payload]."
  (let ((arr (condition-case err
                 (let ((json-array-type 'vector)
                       (json-object-type 'alist)
                       (json-key-type 'symbol))
                   (json-read-from-string json-str))
               (error (message "etherpad: SIO frame parse error: %S" err)
                      nil))))
    (cond ((not (vectorp arr))
           (when arr (message "etherpad: ignoring malformed SIO frame")))
          ((< (length arr) 2)
           (message "etherpad: ignoring short SIO frame"))
          ((equal (aref arr 0) "message")
           (etherpad--handle-message (aref arr 1)))
          (t
           (message "etherpad: unhandled event: %s" (aref arr 0))))))

(defun etherpad--handle-message (msg)
  "Handle an Etherpad protocol message MSG (JSON alist)."
  (if (not (listp msg))
      (message "etherpad: ignoring malformed protocol message: %S" msg)
    (pcase (alist-get 'type msg)
      ("CLIENT_VARS" (etherpad--handle-client-vars
                      (alist-get 'data msg)))
      ("COLLABROOM" (etherpad--handle-collabroom
                     (alist-get 'data msg)))
      (_ (cond ((alist-get 'disconnect msg)
                (message "etherpad: server disconnect: %s"
                         (alist-get 'disconnect msg))
                (setq etherpad--user-disconnected t)
                (etherpad--close-and-resync))
               ((alist-get 'accessStatus msg)
                (message "etherpad: access denied: %s"
                         (alist-get 'accessStatus msg))
                (setq etherpad--user-disconnected t
                      etherpad--token nil)
                (etherpad--close-and-resync))
               ((message "etherpad: unknown message type: %s"
                         (alist-get 'type msg))))))))


;;; Etherpad (EasySync) protocol

;; CLIENT_READY

(defun etherpad--send-client-ready ()
  "Send CLIENT_READY handshake."
  (when (etherpad--live-p)
    (setq etherpad--connecting t)
    (unless etherpad--token
      (setq etherpad--token
            (concat "t."
                    (md5 (format "%s%s%s"
                                 (emacs-pid) (time-to-seconds) (random))))))
    (etherpad--start-connecting-animation)
    (etherpad--send-sio
     "message"
     `((component . "pad")
       (type . "CLIENT_READY")
       (padId . ,etherpad--pad-id)
       (sessionID . nil)
       (token . ,etherpad--token)
       (protocolVersion . 2)
       ;; Current version gets name from `userInfo', previous versions
       ;; used `userName'. Send both for compatibility (?)
       (userInfo . ((name . ,(or etherpad--author-name ""))))
       (userName . ,(or etherpad--author-name ""))))
    (message "etherpad: CLIENT_READY sent")))

;; CLIENT_VARS

(defun etherpad--handle-client-vars (data)
  "Handle CLIENT_VARS DATA and use server snapshot as base."
  (when etherpad-debug
    (message "etherpad-debug: CLIENT_VARS userId=%S keys=%S"
             (alist-get 'userId data)
             (and (listp data) (mapcar #'car data))))
  (etherpad--cancel-timers)
  (condition-case err
      (let* ((collab (alist-get 'collab_client_vars data))
             (attributed (alist-get 'initialAttributedText collab))
             (initial-raw (or (and (listp attributed)
                                   (alist-get 'text attributed))
                              (alist-get 'initialText collab)))
             (attribs (and (listp attributed)
                           (alist-get 'attribs attributed)))
             (user-id (alist-get 'userId data))
             (server-name (alist-get 'userName data))
             (rev (alist-get 'rev collab))
             (preserve etherpad--resync-preserve)
             (old-base (and preserve etherpad--base-text)))
        (unless (and (listp collab)
                     (stringp initial-raw)
                     (stringp user-id))
          (error "Incomplete CLIENT_VARS"))
        (let ((initial (etherpad--ensure-trailing-newline initial-raw)))
          (when (and (stringp server-name)
                     (not (string-empty-p server-name)))
            (setq etherpad--author-name server-name))
          (setq etherpad--author-id user-id
                etherpad--rev (if (numberp rev) rev 0)
                etherpad--base-text initial
                etherpad--users nil
                etherpad--color-palette (alist-get 'colorPalette data)
                etherpad--server-colors
                (etherpad--historical-author-colors data collab)
                etherpad--connecting nil
                etherpad--awaiting-ack nil
                etherpad--inflight-changeset nil
                etherpad--reject-retry-count 0
                etherpad--reconnect-attempts 0
                etherpad--resync-preserve nil)
          (unless preserve
            (setq etherpad--user-colors nil
                  etherpad--user-color-index 0
                  etherpad--untagged-local-edits nil
                  etherpad--pending-attr-changes nil
                  etherpad--inflight-attr-changes nil))
          (etherpad--stop-connecting-animation)
          (etherpad--set-local-user-color data user-id)
          (when preserve
            (etherpad--restore-inflight-attr-changes)
            (etherpad--tag-local-diff old-base)
            (etherpad--refresh-display))
          (if preserve
              (let ((wire (alist-get 'apool collab)))
                (when (and (listp wire) (alist-get 'numToAttrib wire))
                  (setq etherpad--apool
                        (car (etherpad--pool-merge etherpad--apool wire)))))
            (setq etherpad--apool (alist-get 'apool collab)))
          (setq etherpad--author-attrib-num (etherpad--find-author-attrib-num))
          (unless preserve
            (with-silent-modifications
              (erase-buffer)
              (insert initial)
              (goto-char (point-min)))
            (when (and (stringp attribs)
                       (> (length attribs) 0))
              (etherpad--apply-initial-attribs attribs))
            (set-buffer-modified-p nil))
          (etherpad--update-header-line)
          (message "etherpad: connected as %s rev=%d (%d chars) attrib=%s"
                   etherpad--author-id etherpad--rev (length initial)
                   (or etherpad--author-attrib-num "nil"))
          (etherpad--try-send-pending)))
    (error
     (message "etherpad: CLIENT_VARS error: %S; resyncing" err)
     (setq etherpad--connecting nil)
     (etherpad--close-and-resync))))

(defun etherpad--find-author-attrib-num ()
  "Return the pool number for local author, or nil if absent."
  (when etherpad--apool
    (cl-loop for (key . val) in (alist-get 'numToAttrib etherpad--apool)
             when (and (vectorp val) (= (length val) 2)
                       (equal (aref val 0) "author")
                       (equal (aref val 1) etherpad--author-id))
             return (string-to-number (symbol-name key)))))

(defun etherpad--max-attrib-num ()
  "Return highest attribute number present in the pool, or 0."
  (or (cl-loop for (key . _) in
               (and etherpad--apool (alist-get 'numToAttrib etherpad--apool))
               maximize (string-to-number (symbol-name key)))
      0))

(defun etherpad--apool-attrib-num-used-p (num)
  "Return non-nil if attribute number NUM is present in `etherpad--apool'."
  (and etherpad--apool
       (alist-get (intern (number-to-string num))
                  (alist-get 'numToAttrib etherpad--apool))))

(defun etherpad--pool-atnum (pool key value)
  "Return the attribute number for (KEY . VALUE) in POOL, or nil."
  (cl-loop for (num . entry) in (and pool (alist-get 'numToAttrib pool))
           when (and (vectorp entry) (= (length entry) 2)
                     (equal (aref entry 0) key)
                     (equal (aref entry 1) value))
           return (string-to-number (symbol-name num))))

(defun etherpad--pool-max-num (pool)
  "Return the highest attribute number in POOL, or 0."
  (or (cl-loop for (num . _) in (and pool (alist-get 'numToAttrib pool))
               maximize (string-to-number (symbol-name num)))
      0))

(defun etherpad--pool-merge (pool wire)
  "Merge attribute pool WIRE into POOL, keeping POOL's numbering.
Return (POOL . MAPPING), where MAPPING maps WIRE attribute numbers to the
corresponding POOL numbers."
  (let* ((pool (copy-tree (or pool '((numToAttrib) (nextNum . 1)))))
         (mapping nil)
         (next (max 1 (or (alist-get 'nextNum pool)
                          (1+ (etherpad--pool-max-num pool))))))
    (dolist (entry (alist-get 'numToAttrib wire))
      (let ((wire-num (string-to-number (symbol-name (car entry))))
            (value (cdr entry)))
        (when (and (vectorp value) (= (length value) 2))
          (let ((num (or (etherpad--pool-atnum pool (aref value 0) (aref value 1))
                         (progn
                           (while (alist-get (intern (number-to-string next))
                                             (alist-get 'numToAttrib pool))
                             (cl-incf next))
                           (setf (alist-get 'numToAttrib pool)
                                 (cons (cons (intern (number-to-string next)) value)
                                       (alist-get 'numToAttrib pool)))
                           (prog1 next (cl-incf next))))))
            (push (cons wire-num num) mapping)))))
    (setf (alist-get 'nextNum pool)
          (max next (or (alist-get 'nextNum pool) 1)))
    (cons pool (nreverse mapping))))

(defun etherpad--translate-ops (ops mapping)
  "Return OPS with attribute numbers translated through MAPPING."
  (mapcar
   (lambda (op)
     (let ((nums (nth 3 op)))
       (if (null nums)
           op
         (list (nth 0 op) (nth 1 op) (nth 2 op)
               (delq nil (mapcar (lambda (num) (cdr (assq num mapping))) nums))))))
   ops))

(defun etherpad--import-changeset (cs wire-pool)
  "Translate CS from WIRE-POOL numbering into the local attribute pool.
The local pool is extended with any attributes it doesn't already have.
Return a copy of CS with translated attribute numbers."
  (if (not (and cs (listp wire-pool) (alist-get 'numToAttrib wire-pool)))
      cs
    (let ((merged (etherpad--pool-merge etherpad--apool wire-pool)))
      (setq etherpad--apool (car merged))
      (let ((cs (copy-tree cs)))
        (setf (alist-get 'ops cs)
              (etherpad--translate-ops (alist-get 'ops cs) (cdr merged)))
        cs))))

(defun etherpad--resolve-attrib-num ()
  "Return current pool number of local author (or allocate one).
Should never reuse a cached number that the server pool has already assigned to
a different attribute."
  (or (etherpad--find-author-attrib-num)
      (and (integerp etherpad--author-attrib-num)
           (not (etherpad--apool-attrib-num-used-p etherpad--author-attrib-num))
           etherpad--author-attrib-num)
      (setq etherpad--author-attrib-num
            (let ((num (max 1 (or (and etherpad--apool
                                       (alist-get 'nextNum etherpad--apool))
                                  (1+ (etherpad--max-attrib-num))))))
              (while (etherpad--apool-attrib-num-used-p num)
                (cl-incf num))
              num))))

(defun etherpad--apool-with-author ()
  "Return the attribute pool (and ensure local author is present)."
  (if (etherpad--find-author-attrib-num)
      etherpad--apool
    (let* ((num (etherpad--resolve-attrib-num))
           (key (intern (number-to-string num)))
           (entries (and etherpad--apool
                         (alist-get 'numToAttrib etherpad--apool))))
      `((numToAttrib
         . ,(cons (cons key (vector "author" (or etherpad--author-id "")))
                  (cl-remove key entries :key #'car)))
        (nextNum . ,(max (1+ num)
                         (or (and etherpad--apool
                                  (alist-get 'nextNum etherpad--apool))
                             1)))))))

(defun etherpad--changeset-attrib-nums (cs)
  "Return the attribute numbers referenced by CS, in order of appearance."
  (let (nums)
    (dolist (op (alist-get 'ops cs))
      (dolist (num (nth 3 op))
        (cl-pushnew num nums)))
    (nreverse nums)))

(defun etherpad--prepare-for-wire (cs)
  "Compact the changeset CS by dropping any unused local attributes.
Return (WIRE-CS . WIRE-POOL)."
  (let ((pool (list (cons 'numToAttrib nil) (cons 'nextNum 0)))
        (mapping nil)
        (next 0))
    (dolist (num (etherpad--changeset-attrib-nums cs))
      (let ((kv (etherpad--attrib-key-value num)))
        (when kv
          (setf (alist-get 'numToAttrib pool)
                (cons (cons (intern (number-to-string next))
                            (vector (car kv) (cdr kv)))
                      (alist-get 'numToAttrib pool)))
          (push (cons num next) mapping)
          (cl-incf next))))
    (setf (alist-get 'nextNum pool) next)
    ;; keep author in the pool so `numToAttrib' doesn't serialize as null
    (unless (alist-get 'numToAttrib pool)
      (setf (alist-get 'numToAttrib pool)
            (list (cons (intern "0")
                        (vector "author" (or etherpad--author-id ""))))
            (alist-get 'nextNum pool) 1))
    (let ((cs (copy-tree cs)))
      (setf (alist-get 'ops cs)
            (etherpad--translate-ops (alist-get 'ops cs) mapping))
      (cons cs pool))))

;; COLLABROOM

(defun etherpad--handle-collabroom (data)
  "Dispatch a COLLABROOM DATA message by type."
  (if (not (listp data))
      (message "etherpad: ignoring malformed COLLABROOM data")
    (pcase (alist-get 'type data)
      ("NEW_CHANGES" (etherpad--handle-new-changes data))
      ("ACCEPT_COMMIT" (etherpad--handle-accept-commit data))
      ("REJECT_CHANGES" (etherpad--handle-reject-changes data))
      ("USER_NEWINFO" (etherpad--handle-user-newinfo data))
      ("USER_LEAVE" (etherpad--handle-user-leave data)))))

(defun etherpad--finalize-inflight (new-rev)
  "Advance base text past the in-flight change NEW-REV.
Return non-nil if the local base was advanced, or nil for an invalid state."
  (etherpad--cancel-ack-timer)
  (when (and (numberp new-rev) (> new-rev (or etherpad--rev 0)))
    (setq etherpad--rev new-rev))
  (let ((ok t))
    (when etherpad--inflight-changeset
      (let ((base (etherpad--apply-changeset-to-string
                   etherpad--inflight-changeset etherpad--base-text)))
        (if (stringp base)
            (setq etherpad--base-text base)
          (setq ok nil))))
    (etherpad--clear-inflight)
    (setq etherpad--reject-retry-count 0)
    (when ok
      (setq etherpad--inflight-attr-changes nil))
    ok))

(defun etherpad--handle-new-changes (data)
  "Merge the incoming changeset in DATA into the local buffer.
Remote changes are transformed against any unacknowledged local edits."
  (condition-case err
      (let* ((wire (alist-get 'changeset data))
             (cs (etherpad--parse-changeset wire))
             (new-rev (alist-get 'newRev data))
             (author (alist-get 'author data)))
        ;; The server sends a compact wire pool per changeset
        ;; translate its attribute numbers into the local pool if needed
        (setq cs (etherpad--import-changeset cs (alist-get 'apool data)))
        (cond
         ((and wire (not cs))
          (message "etherpad: malformed NEW_CHANGES changeset; resyncing")
          (etherpad--resync-preserving-buffer))
         (cs
          (cond
           ((and (numberp new-rev) (<= new-rev (or etherpad--rev 0)))
            (when etherpad-debug
              (message "etherpad-debug: skip stale NEW_CHANGES new-rev=%d rev=%d"
                       new-rev etherpad--rev)))
           ((and (numberp new-rev)
                 (> new-rev (1+ (or etherpad--rev 0))))
            (message "etherpad: revision gap %s -> %d; resyncing"
                     (or etherpad--rev "?") new-rev)
            (etherpad--resync-preserving-buffer))
           ((and (equal author etherpad--author-id)
                 etherpad--awaiting-ack)
            (if (and (numberp new-rev)
                     (= new-rev (1+ (or etherpad--rev 0))))
                (if (etherpad--finalize-inflight new-rev)
                    (etherpad--try-send-pending)
                  (message "etherpad: in-flight finalize failed; resyncing")
                  (etherpad--resync-preserving-buffer))
              (message "etherpad: unexpected own-change revision; resyncing")
              (etherpad--resync-preserving-buffer)))
           ((progn
              (when (and (stringp author)
                         (not (equal author etherpad--author-id)))
                (etherpad--ensure-user-color author))
              (etherpad--apply-remote-change cs new-rev))
            (message "etherpad: applied %s (rev %d)"
                     (etherpad--find-author-name author) (or etherpad--rev 0))
            (etherpad--try-send-pending))
           (t
            (message
             "etherpad: NEW_CHANGES out of sync (old-len=%S base-len=%d). resyncing"
             (alist-get 'old-len cs) (length (or etherpad--base-text "")))
            (etherpad--resync-preserving-buffer))))
         (t
          (when etherpad-debug
            (message "etherpad-debug: NEW_CHANGES without changeset"))))
        (etherpad--update-header-line))
    (error
     (message "etherpad: NEW_CHANGES error: %S; resyncing" err)
     (etherpad--resync-preserving-buffer))))

(defun etherpad--resync-preserving-buffer ()
  "Reconnect, use server snapshot as base while keeping local text.
Any unacknowledged local edits are kept and re-sent using the new base."
  (unless (or etherpad--user-disconnected
              (timerp etherpad--stuck-reconnect-timer))
    (etherpad--restore-inflight-attr-changes)
    (etherpad--cancel-ack-timer)
    (etherpad--cancel-connect-timer)
    (setq etherpad--resync-preserve t)
    (etherpad--run-buffer-timer
     'etherpad--stuck-reconnect-timer 1.0
     (lambda ()
       (unless etherpad--user-disconnected
         (setq etherpad--resync-preserve t)
         (etherpad--reconnect))))))

;; ACCEPT_COMMIT

(defun etherpad--handle-accept-commit (data)
  "Handle ACCEPT_COMMIT DATA and flush any pending changes."
  (let ((new-rev (alist-get 'newRev data))
        (rev (or etherpad--rev 0)))
    (cond
     ((not (numberp new-rev))
      (if etherpad--awaiting-ack
          (progn
            (message "etherpad: ACCEPT_COMMIT without newRev; resyncing")
            (etherpad--cancel-ack-timer)
            (etherpad--clear-inflight)
            (etherpad--resync-preserving-buffer))
        (when etherpad-debug
          (message "etherpad-debug: ignoring stale ACCEPT_COMMIT"))))
     ((<= new-rev rev)
      (when etherpad-debug
        (message "etherpad-debug: ignoring duplicate ACCEPT_COMMIT rev=%d (current %d)"
                 new-rev rev)))
     ((= new-rev (1+ rev))
      (if (or etherpad--awaiting-ack etherpad--inflight-changeset)
          (if (etherpad--finalize-inflight new-rev)
              (progn
                (etherpad--update-header-line)
                (etherpad--try-send-pending))
            (message "etherpad: unusable ACCEPT_COMMIT; resyncing")
            (etherpad--resync-preserving-buffer))
        (message "etherpad: ACCEPT_COMMIT for unknown change; resyncing")
        (etherpad--resync-preserving-buffer)))
     (t
      (message "etherpad: ACCEPT_COMMIT revision gap %d -> %d; resyncing"
               rev new-rev)
      (etherpad--cancel-ack-timer)
      (etherpad--clear-inflight)
      (etherpad--resync-preserving-buffer)))))

;; REJECT_CHANGES

(defun etherpad--handle-reject-changes (data)
  "Handle REJECT_CHANGES DATA for local USER_CHANGES."
  (etherpad--cancel-ack-timer)
  (if (not (or etherpad--awaiting-ack
               etherpad--inflight-changeset))
      (when etherpad-debug
        (message "etherpad-debug: ignoring stale REJECT_CHANGES"))
    (let ((count etherpad--reject-retry-count))
      (message "etherpad: USER_CHANGES rejected: %s (retry #%d)"
               (or (alist-get 'reason data) "unknown") (1+ count))
      (etherpad--restore-inflight-attr-changes)
      (etherpad--clear-inflight)
      (if (>= count 5)
          (progn
            (setq etherpad--reject-retry-count 0)
            (etherpad--resync-preserving-buffer))
        (setq etherpad--reject-retry-count (1+ count))
        (etherpad--in-buffer-later (current-buffer)
                                   (min (* (expt 2 count) 0.1) 1.0)
                                   #'etherpad--try-send-pending)))))

(defun etherpad--find-author-name (author-id)
  "Return the display name for AUTHOR-ID, or fall back to a short label."
  (or (alist-get author-id etherpad--users nil nil #'equal)
      (and (stringp author-id)
           (let ((stripped (string-remove-prefix "a." author-id)))
             (concat "user:" (substring stripped 0 (min 8 (length stripped))))))
      author-id
      "unknown"))

(defun etherpad--palette-color (palette index)
  "Return the color at INDEX in PALETTE, or nil.
PALETTE may be a vector (as decoded from JSON) or a list."
  (when (and (integerp index) (>= index 0))
    (cond ((vectorp palette)
           (and (< index (length palette)) (aref palette index)))
          ((listp palette)
           (nth index palette)))))

(defun etherpad--historical-author-colors (data collab)
  "Return (AUTHOR-ID . COLOR) pairs from CLIENT_VARS DATA and COLLAB."
  (let ((palette (alist-get 'colorPalette data))
        (history (alist-get 'historicalAuthorData collab)))
    (when (listp history)
      (cl-loop for (key . info) in history
               for id = (if (symbolp key) (symbol-name key) key)
               for color = (and (listp info)
                                (etherpad--palette-color
                                 palette (alist-get 'colorId info)))
               when (and (stringp id) (stringp color))
               collect (cons id color)))))

(defun etherpad--ensure-user-color (author-id &optional color-id)
  "Return AUTHOR-ID's colour, using server COLOR-ID when available."
  (let ((server-color
         (or (etherpad--palette-color etherpad--color-palette color-id)
             (alist-get author-id etherpad--server-colors nil nil #'equal)))
        (existing (alist-get author-id etherpad--user-colors nil nil #'equal)))
    (cond (server-color
           (unless (equal existing server-color)
             (setq etherpad--user-colors
                   (cons (cons author-id server-color)
                         (assoc-delete-all author-id etherpad--user-colors))))
           server-color)
          (existing existing)
          (t
           (let ((color (nth (mod etherpad--user-color-index
                                  (length etherpad-user-color-palette))
                             etherpad-user-color-palette)))
             (cl-incf etherpad--user-color-index)
             (push (cons author-id color) etherpad--user-colors)
             color)))))

(defun etherpad--set-local-user-color (data user-id)
  "Record the server-assigned colour for USER-ID from CLIENT_VARS DATA."
  (let* ((palette (alist-get 'colorPalette data))
         (color (etherpad--palette-color palette (alist-get 'userColor data))))
    (when (and (stringp user-id) (stringp color))
      (setq etherpad--user-colors
            (cons (cons user-id color)
                  (assoc-delete-all user-id etherpad--user-colors))
            etherpad--server-colors
            (cons (cons user-id color)
                  (assoc-delete-all user-id etherpad--server-colors))))
    (when (stringp user-id)
      (etherpad--ensure-user-color user-id))))

(defun etherpad--local-user ()
  "Return the local user as an (ID . NAME) pair, or nil."
  (when (and (stringp etherpad--author-id)
             (not (string-empty-p etherpad--author-id)))
    (cons etherpad--author-id (or etherpad--author-name "anonymous"))))

(defun etherpad--all-users ()
  "Return local and remote users as an alist of (ID . NAME)."
  (let ((local (etherpad--local-user)))
    (if (and local (not (assoc (car local) etherpad--users)))
        (cons local etherpad--users)
      etherpad--users)))

;; USER_NEWINFO

(defun etherpad--handle-user-newinfo (data)
  "Handle USER_NEWINFO DATA."
  (let ((info (and (listp data) (alist-get 'userInfo data))))
    (when (listp info)
      (when-let* ((id (alist-get 'userId info))
                  ((stringp id)))
        (let ((name (alist-get 'name info))
              (old-color (alist-get id etherpad--user-colors nil nil #'equal)))
          (setq etherpad--users (assoc-delete-all id etherpad--users))
          (push (cons id (if (stringp name) name "anonymous"))
                etherpad--users)
          (let ((color (etherpad--ensure-user-color
                        id (alist-get 'colorId info))))
            (unless (equal old-color color)
              (etherpad--refresh-faces))))
        (etherpad--update-header-line)))))

;; USER_LEAVE

(defun etherpad--handle-user-leave (data)
  "Handle USER_LEAVE DATA."
  (let ((info (and (listp data) (alist-get 'userInfo data))))
    (when (listp info)
      (when-let* ((id (alist-get 'userId info))
                  ((stringp id)))
        (setq etherpad--users (assoc-delete-all id etherpad--users))
        (etherpad--update-header-line)))))

;; Header line

(defun etherpad--user-count-label (&optional users)
  "Return a short mode/header line label for USERS or all connected users."
  (let ((count (length (if users users (etherpad--all-users)))))
    (format "[%d user%s]" count (if (= count 1) "" "s"))))

(defun etherpad--update-header-line ()
  "Update `header-line-format' with pad, revision, and user info."
  (let* ((all-users (etherpad--all-users))
         (users (mapconcat
                 (lambda (user)
                   (let ((color (alist-get (car user) etherpad--user-colors
                                           nil nil #'equal)))
                     (propertize (cdr user)
                                 'face (and color (list :foreground color)))))
                 all-users " ")))
    (setq-local header-line-format
                (format " %s  %s %s  %s %s%s"
                        (propertize (or etherpad--pad-id "?")
                                    'face 'header-line-highlight)
                        (propertize (etherpad--connection-status-label)
                                    'face 'font-lock-comment-face)
                        (propertize (concat "rev="
                                            (number-to-string
                                             (or etherpad--rev 0)))
                                    'face 'font-lock-comment-face)
                        (propertize (etherpad--user-count-label all-users)
                                    'face 'header-line-highlight)
                        (propertize (if all-users "| " "")
                                    'face 'header-line-highlight)
                        users))))


;; Changeset wire format
;;  -> Z:<old-len><sign><delta><ops>$<char-bank>

(defun etherpad--scan-base36 (s pos &optional limit)
  "Scan base-36 digits in S starting at POS.
Don't scan at or beyond an optional LIMIT.
Return (NUM . NEW-POS), where NUM is 0 if no digits found."
  (let* ((s-len (length s))
         (end pos)
         (len (min (or limit s-len) s-len)))
    (while (and (< end len)
                (etherpad--base36-digit-p (aref s end)))
      (setq end (1+ end)))
    (cons (etherpad--from-base36 (substring s pos end)) end)))

(defun etherpad--parse-ops-string (s pos end)
  "Parse ops from S between POS and END, stopping early at `$'.
Ignores truncated attributes/opcodes to avoid reading past END."
  (let ((ops nil))
    (while (and (< pos end) (/= (aref s pos) ?$))
      (let (attribs (lines 0))
        (while (and (< pos end) (= (aref s pos) ?*))
          (let ((scan (etherpad--scan-base36 s (1+ pos) end)))
            (if (<= (cdr scan) (1+ pos))
                (setq pos end)
              (push (car scan) attribs)
              (setq pos (cdr scan)))))
        (when (and (< pos end) (= (aref s pos) ?|))
          (let ((scan (etherpad--scan-base36 s (1+ pos) end)))
            (if (<= (cdr scan) (1+ pos))
                (setq pos end)
              (setq lines (car scan) pos (cdr scan)))))
        (if (>= pos end)
            (setq pos end)
          (let* ((opcode (aref s pos))
                 (kind (pcase opcode
                         (?+ "insert")
                         (?- "delete")
                         (?= "keep")))
                 (scan (etherpad--scan-base36 s (1+ pos) end)))
            (if (and kind (> (cdr scan) (1+ pos)))
                (progn
                  (push (list kind (car scan) lines (nreverse attribs)) ops)
                  (setq pos (cdr scan)))
              (setq pos end))))))
    (nreverse ops)))

(defun etherpad--parse-changeset (wire)
  "Parse changeset WIRE into an alist of old-len, net-delta, ops, char-bank.
Return nil if WIRE is incomplete, lacks the `$' separator, or has an
invalid changeset header."
  (when (and (stringp wire) (string-prefix-p "Z:" wire))
    (condition-case nil
        (let* ((wire-len (length wire))
               (scanned (etherpad--scan-base36 wire 2))
               (old-len (car scanned))
               (pos (cdr scanned)))
          (when (and (> pos 2) (< pos wire-len))
            (let* ((sign (aref wire pos))
                   (scanned (etherpad--scan-base36 wire (1+ pos)))
                   (delta (car scanned))
                   (dollar (string-match-p "\\$" wire (cdr scanned))))
              (when (and dollar (memq sign '(?> ?<)))
                (list (cons 'old-len old-len)
                      (cons 'net-delta (if (eq sign ?>) delta (- delta)))
                      (cons 'ops (etherpad--parse-ops-string
                                  wire (cdr scanned) dollar))
                      (cons 'char-bank (substring wire (1+ dollar))))))))
      (error nil))))

(defun etherpad--serialize-changeset (old-len net-delta ops char-bank)
  "Serialize OLD-LEN, NET-DELTA, OPS, and CHAR-BANK to Etherpad wire format."
  (format "Z:%s%s%s%s$%s"
          (etherpad--to-base36 old-len)
          (if (< net-delta 0) "<" ">")
          (etherpad--to-base36 (abs net-delta))
          (etherpad--serialize-ops ops)
          char-bank))

(defun etherpad--serialize-ops (ops)
  "Serialize OPS to a wire ops string."
  (mapconcat
   (lambda (op)
     (let ((opcode (nth 0 op))
           (count (nth 1 op))
           (lines (nth 2 op))
           (attribs (nth 3 op)))
       (concat
        (mapconcat (lambda (a)
                     (concat "*" (etherpad--to-base36 a)))
                   attribs "")
        (if (> lines 0)
            (concat "|" (etherpad--to-base36 lines))
          "")
        (pcase opcode
          ("insert" "+")
          ("delete" "-")
          ("keep" "=")
          (_ "+"))
        (etherpad--to-base36 count))))
   ops ""))


;;; Apply changesets

(defun etherpad--apply-cs-core (text ops char-bank &optional attrib-resolver)
  "Apply OPS with CHAR-BANK to TEXT, and return the result string.
The optional ATTRIB-RESOLVER function receives an op's attribute indices and
returns a plist (or nil) for inserted text."
  (with-temp-buffer
    (let ((text-len (length text))
          (bank-len (length char-bank))
          (src 0)
          (bank 0))
      (dolist (op ops)
        (let ((opcode (nth 0 op))
              (count (nth 1 op))
              (attribs (nth 3 op)))
          (pcase opcode
            ("keep"
             (let ((end (min (+ src count) text-len)))
               (insert (substring text src end))
               (setq src end)))
            ("delete"
             (cl-incf src count))
            ("insert"
             (let ((end (min (+ bank count) bank-len))
                   (start (point)))
               (insert (substring char-bank bank end))
               (when attrib-resolver
                 (when-let* ((props (funcall attrib-resolver attribs)))
                   (add-text-properties start (point) props)))
               (setq bank end))))))
      (when (< src text-len)
        (insert (substring text src)))
      (buffer-substring (point-min) (point-max)))))

(defun etherpad--attribute-property (key)
  "Return the text property symbol for Etherpad attribute KEY."
  (intern (concat "etherpad-attr-" key)))

(defun etherpad--attr (pos key)
  "Return Etherpad attribute KEY at buffer position POS."
  (pcase key
    ("list" (get-text-property pos 'etherpad-list))
    ("start" (get-text-property pos 'etherpad-list-start))
    (_ (get-text-property pos (etherpad--attribute-property key)))))

(defun etherpad--resolve-attrib-props (attribs)
  "Resolve pool indices ATTRIBS to text properties.
Sets `etherpad-author', list attributes, and `etherpad-attr-KEY' for others."
  (when (and etherpad--apool attribs)
    (let ((nta (alist-get 'numToAttrib etherpad--apool))
          (author-id nil) (list-attr nil) (list-start nil) (generic nil))
      (cl-loop for n in attribs
               for entry = (alist-get (intern (number-to-string n)) nta)
               when (and (vectorp entry) (= (length entry) 2))
               do (let ((key (aref entry 0))
                        (value (aref entry 1)))
                    (pcase key
                      ("author" (setq author-id value))
                      ("list" (setq list-attr value))
                      ("start" (setq list-start value))
                      (_ (setq generic
                               (append generic
                                       (list (etherpad--attribute-property key)
                                             (unless (equal value "") value))))))))
      (let ((props generic))
        (when (or list-attr list-start)
          (setq props
                (append
                 props
                 (when list-attr
                   (list 'etherpad-list
                         (unless (equal list-attr "") list-attr)))
                 (when list-start
                   (list 'etherpad-list-start
                         (unless (equal list-start "")
                           (string-to-number list-start)))))))
        (when author-id
          (setq props (append props (list 'etherpad-author author-id))))
        props))))

(defun etherpad--apply-initial-attribs (attribs)
  "Parse ATTRIBS and apply author text properties to the buffer.
ATTRIBS is an ops string from initialAttributedText."
  (condition-case err
      (with-silent-modifications
        (let ((ops (etherpad--parse-ops-string
                    attribs 0 (length attribs))))
          (if (null ops)
              (message "etherpad: attribs parse error: %S" attribs)
            (let ((pos 1))
              (dolist (op ops)
                (pcase (nth 0 op)
                  ("insert"
                   (let ((end (+ pos (nth 1 op))))
                     (when-let* ((resolved (etherpad--resolve-attrib-props
                                            (nth 3 op))))
                       (add-text-properties pos end resolved)
                       (when-let* ((author (plist-get resolved
                                                      'etherpad-author)))
                         (etherpad--ensure-user-color author)))
                     (setq pos end)))
                  ("keep"
                   (cl-incf pos (nth 1 op)))
                  ("delete" nil)))
              (etherpad--refresh-display)))))
    (error (message "etherpad: failed to apply initial attribs: %s"
                    (error-message-string err)))))

(defun etherpad--list-level (list-attr)
  "Return the indentation level encoded in LIST-ATTR."
  (if (and (stringp list-attr)
           (string-match "\\([0-9]+\\)\\'" list-attr))
      (max 1 (string-to-number (match-string 1 list-attr)))
    1))

(defun etherpad--list-prefix (list-attr counters)
  "Return the display prefix for LIST-ATTR using COUNTERS."
  (let* ((level (min (etherpad--list-level list-attr) (length counters)))
         (indent (make-string (* etherpad--list-indent-width
                                  (1- level))
                              ?\s)))
    (concat indent
            (if (string-prefix-p "number" list-attr)
                (concat (mapconcat
                         (lambda (n) (number-to-string (or n 1)))
                         (cl-loop for i below level
                                  collect (aref counters i))
                         ".")
                        ". ")
              (concat etherpad-list-bullet " ")))))

(defun etherpad--line-heading (pos)
  "Return the non-empty heading value at POS, or nil."
  (let ((value (etherpad--attr pos "heading")))
    (and (stringp value) (not (string-empty-p value)) value)))

(defun etherpad--line-image (pos)
  "Return the non-empty image source at POS, or nil."
  (let ((value (etherpad--attr pos "img")))
    (and (stringp value) (not (string-empty-p value)) value)))

(defun etherpad--line-marker-info (pos)
  "Return marker information for POS as (ROLE . PLIST), or nil.
PLIST contains :list, :start, :heading and :image values."
  (when (eq (char-after pos) ?*)
    (let ((list-attr (get-text-property pos 'etherpad-list))
          (start (get-text-property pos 'etherpad-list-start))
          (heading (etherpad--line-heading pos))
          (image (etherpad--line-image pos))
          (lmkr (etherpad--attr pos "lmkr")))
      (when (or list-attr heading image lmkr)
        (cons (cond (image 'image)
                    (heading 'heading)
                    (list-attr 'list)
                    (t 'marker))
              (list :list list-attr :start start
                    :heading heading :image image))))))

(defun etherpad--line-marker-p (pos)
  "Return non-nil when POS is an Etherpad line marker."
  (etherpad--line-marker-info pos))

(defun etherpad--line-marker-role (pos)
  "Return the display role of the marker at POS.
One of `image', `heading', `list', `marker', or nil."
  (car-safe (etherpad--line-marker-info pos)))

(defun etherpad--set-marker-display (bol limit value)
  "Set Etherpad marker display VALUE on the marker at BOL, with LIMIT."
  (add-text-properties bol limit
                       (list 'display value
                             'etherpad-marker-display t)))


;;; Formatting properties & text faces

(defconst etherpad--formatting-properties
  '(etherpad-attr-bold
    etherpad-attr-italic
    etherpad-attr-underline
    etherpad-attr-strikethrough
    etherpad-attr-strike
    etherpad-attr-code
    etherpad-attr-heading)
  "Text properties which affect inline formatting faces.")

(defconst etherpad--face-properties
  (append '(etherpad-author etherpad-managed-face)
          etherpad--formatting-properties)
  "Text properties which affect Etherpad faces.")

(defconst etherpad--attr-properties
  (append etherpad--face-properties
          '(etherpad-list
            etherpad-list-start
            etherpad-attr-img
            etherpad-attr-lmkr))
  "Text properties managed by Etherpad display handling.")

(defun etherpad--attr-property-present-p ()
  "Return non-nil when Etherpad text properties are present."
  (let ((properties (if etherpad-author-colors
                        etherpad--attr-properties
                      (remq 'etherpad-author etherpad--attr-properties))))
    (or (cl-some (lambda (prop)
                   (text-property-not-all
                    (point-min) (point-max) prop nil))
                 properties)
        (text-property-not-all (point-min) (point-max) 'display nil))))

(defun etherpad--attribute-on-p (value)
  "Return non-nil when attribute VALUE is present."
  (and (stringp value) (not (string-empty-p value))))

(defun etherpad--format-faces-at (pos)
  "Return inline formatting faces for buffer position POS."
  (delq nil
        (list
         (and (etherpad--attribute-on-p
               (etherpad--attr pos "bold")) 'bold)
         (and (etherpad--attribute-on-p
               (etherpad--attr pos "italic")) 'italic)
         (and (etherpad--attribute-on-p
               (etherpad--attr pos "underline")) 'underline)
         (and (or (etherpad--attribute-on-p
                   (etherpad--attr pos "strikethrough"))
                  (etherpad--attribute-on-p (etherpad--attr pos "strike")))
              '(:strike-through t))
         (and (etherpad--attribute-on-p (etherpad--attr pos "code"))
              'fixed-pitch))))

(defun etherpad--compose-face (pos)
  "Return the composed face specification for buffer position POS."
  (let* ((author (get-text-property pos 'etherpad-author))
         (color (and etherpad-author-colors author
                     (alist-get author etherpad--user-colors nil nil #'equal)))
         (bol (save-excursion
                (goto-char pos)
                (line-beginning-position)))
         (heading (etherpad--heading-face (etherpad--line-heading bol))))
    (delq nil
          (append
           (when color (list (list :foreground color)))
           (when heading (list heading))
           (etherpad--format-faces-at pos)))))

(defun etherpad--face-boundaries ()
  "Return ascending positions where Etherpad faces may change."
  (let ((min (point-min))
        (max (point-max))
        (positions (list (point-min) (point-max))))
    (dolist (prop etherpad--face-properties)
      (let ((pos min))
        (while (< pos max)
          (push pos positions)
          (setq pos (next-single-property-change pos prop nil max)))))
    (save-excursion
      (goto-char min)
      (while (< (point) max)
        (push (line-beginning-position) positions)
        (push (line-end-position) positions)
        (forward-line 1)))
    (sort (delete-dups positions) #'<)))

(defun etherpad--refresh-faces ()
  "Apply composed formatting and author faces to the buffer."
  (when (buffer-live-p (current-buffer))
    (with-silent-modifications
      (let ((boundaries (etherpad--face-boundaries)))
        (while (cdr boundaries)
          (let* ((start (car boundaries))
                 (end (cadr boundaries))
                 (spec (etherpad--compose-face start)))
            (if spec
                (progn
                  (put-text-property start end 'etherpad-managed-face t)
                  (put-text-property start end 'face spec))
              (when (get-text-property start 'etherpad-managed-face)
                (remove-text-properties
                 start end '(face nil etherpad-managed-face nil)))))
          (setq boundaries (cdr boundaries)))))))


;;; Images

(defconst etherpad--image-mime-types
  '(("image/png" . png)
    ("image/jpeg" . jpeg)
    ("image/jpg" . jpeg)
    ("image/gif" . gif)
    ("image/webp" . webp)
    ("image/svg+xml" . svg)
    ("image/bmp" . bmp))
  "Mapping of data-URI image MIME types to image types.")

(defun etherpad--image-create (data type)
  "Create an image from DATA of TYPE, honouring the size options."
  (let ((props (delq nil
                     (list
                      (and (numberp etherpad-image-max-width)
                           (> etherpad-image-max-width 0)
                           :max-width)
                      (and (numberp etherpad-image-max-width)
                           (> etherpad-image-max-width 0)
                           etherpad-image-max-width)
                      (and (numberp etherpad-image-max-height)
                           (> etherpad-image-max-height 0)
                           :max-height)
                      (and (numberp etherpad-image-max-height)
                           (> etherpad-image-max-height 0)
                           etherpad-image-max-height)))))
    (condition-case nil
        (apply #'create-image data type t props)
      (error nil))))

(defun etherpad--image-data-within-cap-p (data)
  "Return non-nil when DATA is within `etherpad-image-max-bytes'."
  (or (not (numberp etherpad-image-max-bytes))
      (<= (length data) etherpad-image-max-bytes)))

(defun etherpad--data-uri-image (src)
  "Return an image from data URI SRC, or nil."
  (when (string-match "\\`data:\\([^;,]+?\\)\\(;[^,]*\\)?," src)
    (let* ((mime (downcase (match-string 1 src)))
           (params (or (match-string 2 src) ""))
           (payload (substring src (match-end 0)))
           (type (cdr (assoc mime etherpad--image-mime-types)))
           (data (condition-case nil
                     (if (string-match-p "base64" params)
                         (base64-decode-string payload)
                       (url-unhex-string payload))
                   (error nil))))
      (when (and type data
                 (etherpad--image-data-within-cap-p data))
        (etherpad--image-create data type)))))

(defun etherpad--image-cache-trim ()
  "Remove least recently used images beyond `etherpad-image-cache-size'."
  (when (integerp etherpad-image-cache-size)
    (let ((candidates (reverse etherpad--image-cache-order)))
      (while (and candidates
                  (> (hash-table-count etherpad--image-cache)
                     etherpad-image-cache-size))
        (let* ((src (pop candidates))
               (entry (gethash src etherpad--image-cache)))
          (when (and entry (not (eq (car entry) 'pending)))
            (remhash src etherpad--image-cache)
            (setq etherpad--image-cache-order
                  (delete src etherpad--image-cache-order))))))))

(defun etherpad--image-cache-set (src value)
  "Set the cached VALUE for image SRC, keeping any existing entries intact."
  (let ((entry (gethash src etherpad--image-cache)))
    (if entry
        (setcar entry value)
      (puthash src (list value) etherpad--image-cache))
    (setq etherpad--image-cache-order
          (cons src (delete src etherpad--image-cache-order)))
    (etherpad--image-cache-trim)))

(defun etherpad--fetch-image-async (src buffer)
  "Fetch image SRC asynchronously and refresh BUFFER when it arrives."
  (let ((url-show-status nil))
    (condition-case nil
        (url-retrieve
         src
         (lambda (status)
           (let ((value 'failed))
             (unless (plist-get status :error)
               (condition-case nil
                   (let* ((body-start
                           (save-excursion
                             (goto-char (point-min))
                             (if (search-forward "\n\n" nil t)
                                 (point)
                               (point-max))))
                          (data (buffer-substring-no-properties
                                 body-start (point-max))))
                     (when (etherpad--image-data-within-cap-p data)
                       (setq value (or (etherpad--image-create data nil)
                                       'failed))))
                 (error (setq value 'failed))))
             (etherpad--image-cache-set src value)
             (when (buffer-live-p buffer)
               (with-current-buffer buffer
                 (etherpad--refresh-display)))))
         nil t)
      (error nil))))

(defun etherpad--decode-image-now (src buffer)
  "Decode pending data URI SRC and refresh BUFFER."
  (let ((entry (gethash src etherpad--image-cache)))
    (when (eq (car-safe entry) 'pending)
      (etherpad--image-cache-set
       src (or (etherpad--data-uri-image src) 'failed))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (etherpad--refresh-display))))))

(defun etherpad--decode-image-later (src buffer)
  "Decode data URI SRC after an idle delay and refresh BUFFER.
Decoding can be deferred so opening a pad with large images stays responsive."
  (run-with-idle-timer 0.1 nil #'etherpad--decode-image-now src buffer))

(defun etherpad--image-for (src)
  "Return the cached image for SRC, or `pending' or `failed'."
  (if (or (not etherpad-display-images)
          (not (display-images-p)))
      'failed
    (let ((entry (gethash src etherpad--image-cache)))
      (if entry
          (car entry)
        (cond
         ((string-prefix-p "data:" src)
          (etherpad--image-cache-set src 'pending)
          (etherpad--decode-image-later src (current-buffer))
          'pending)
         ((and (string-match-p "\\`https?://" src)
               etherpad-display-remote-images)
          (etherpad--image-cache-set src 'pending)
          (etherpad--fetch-image-async src (current-buffer))
          'pending)
         (t
          (etherpad--image-cache-set src 'failed)
          'failed))))))

(defun etherpad--image-display (src &optional pos)
  "Return a display value for image SRC.
If POS is given, the resolved entry for the character at POS is cached
to avoid re-hashing large images on every buffer refresh."
  (let* ((state (and pos (get-text-property pos 'etherpad-image-state)))
         (value (if (and state (eq (car state) src))
                    (car (cdr state))
                  (let ((resolved (etherpad--image-for src)))
                    (when pos
                      (when-let* ((entry (gethash src etherpad--image-cache)))
                        (put-text-property pos (1+ pos) 'etherpad-image-state
                                           (cons src entry))))
                    resolved))))
    (if (or (eq value 'pending) (eq value 'failed) (null value))
        (propertize "[image]" 'face 'shadow)
      value)))

(defun etherpad--refresh-display ()
  "Display Etherpad attributes as indented, styled or replaced lines.
The buffer text is left unchanged."
  (when (and (buffer-live-p (current-buffer))
             (etherpad--attr-property-present-p))
    (with-silent-modifications
      (save-excursion
        (goto-char (point-min))
        (let ((counters (make-vector 10 nil)))
          (while (not (eobp))
            (let* ((bol (line-beginning-position))
                   (eol (line-end-position))
                   (limit (min (1+ bol) (point-max)))
                   (info (etherpad--line-marker-info bol))
                   (role (car-safe info)))
              (when (get-text-property bol 'etherpad-marker-display)
                (remove-text-properties
                 bol limit '(display nil etherpad-marker-display nil)))
              ;; Clear prefixes from moved markers
              (let ((pos (1+ bol)))
                (while (< pos eol)
                  (when (get-text-property pos 'etherpad-marker-display)
                    (remove-text-properties
                     pos (min (1+ pos) eol)
                     '(display nil etherpad-marker-display nil)))
                  (cl-incf pos)))
              (pcase role
                ('list
                 (let* ((marker (cdr info))
                        (list-attr (plist-get marker :list))
                        (start (plist-get marker :start))
                        (level (min (etherpad--list-level list-attr)
                                    (length counters)))
                        (numbered (string-prefix-p "number" list-attr)))
                   (when numbered
                     ;; start=1 resets counter for current level, otherwise increment.
                     (when (and (integerp start) (= start 1))
                       (aset counters (1- level) 0)
                       (when (= level 1)
                         (aset counters 1 0)))
                     (aset counters (1- level)
                           (1+ (or (aref counters (1- level)) 0))))
                   (etherpad--set-marker-display
                    bol limit (etherpad--list-prefix list-attr counters))))
                ('heading
                 (etherpad--set-marker-display bol limit ""))
                ('image
                 (etherpad--set-marker-display
                  bol limit
                  (etherpad--image-display (plist-get (cdr info) :image) bol)))
                ('marker nil))
              (forward-line 1)))))
        (etherpad--refresh-faces))))

(defalias 'etherpad--refresh-list-display #'etherpad--refresh-display)

(defun etherpad--pool-attrib-num (key value)
  "Return the pool number for attribute (KEY . VALUE), or nil."
  (when etherpad--apool
    (cl-loop for (num . entry) in (alist-get 'numToAttrib etherpad--apool)
             when (and (vectorp entry) (= (length entry) 2)
                       (equal (aref entry 0) key)
                       (equal (aref entry 1) value))
             return (string-to-number (symbol-name num)))))

(defun etherpad--ensure-attrib-num (key value)
  "Return the pool number for attribute (KEY . VALUE), adding it if needed."
  (or (etherpad--pool-attrib-num key value)
      (let* ((pool (copy-tree (or etherpad--apool
                                  '((numToAttrib) (nextNum . 1)))))
             (num (max 1 (or (alist-get 'nextNum pool)
                             (1+ (etherpad--max-attrib-num))))))
        (while (alist-get (intern (number-to-string num))
                          (alist-get 'numToAttrib pool))
          (cl-incf num))
        (setf (alist-get 'numToAttrib pool)
              (cons (cons (intern (number-to-string num))
                          (vector key value))
                    (alist-get 'numToAttrib pool)))
        (setf (alist-get 'nextNum pool) (1+ num))
        (setq etherpad--apool pool)
        num)))

(defun etherpad--attrib-key-value (num)
  "Return (KEY . VALUE) for pool number NUM, or nil."
  (let ((entry (alist-get (intern (number-to-string num))
                          (alist-get 'numToAttrib etherpad--apool))))
    (when (and (vectorp entry) (= (length entry) 2))
      (cons (aref entry 0) (aref entry 1)))))

(defun etherpad--sort-attrib-nums (nums)
  "Return NUMS sorted by their pool attribute (KEY . VALUE)."
  (sort (delete-dups (copy-sequence nums))
        (lambda (a b)
          (let ((ka (etherpad--attrib-key-value a))
                (kb (etherpad--attrib-key-value b)))
            (cond
             ((and ka kb)
              (string< (concat (car ka) "\0" (cdr ka))
                       (concat (car kb) "\0" (cdr kb))))
             (ka t)
             (kb nil)
             (t (< a b)))))))

(defun etherpad--list-attribs (list-attr start &optional include-start-removal)
  "Return pool numbers for LIST-ATTR and START.
If INCLUDE-START-REMOVAL is non-nil, a missing START is encoded as an empty
value attribute to remove any stale server values."
  (delq nil
        (list (etherpad--ensure-attrib-num "list" list-attr)
              (etherpad--ensure-attrib-num "lmkr" "1")
              (cond ((integerp start)
                     (etherpad--ensure-attrib-num
                      "start" (number-to-string start)))
                    (include-start-removal
                     (etherpad--ensure-attrib-num "start" ""))))))

(defun etherpad--list-indent-level (position)
  "Return the list level for indentation before POSITION."
  (save-excursion
    (goto-char position)
    (max 1 (min 9 (1+ (/ (current-column)
                         etherpad--list-indent-width))))))

(defun etherpad--note-pending-attr-change (pos)
  "Record a pending list attribute change at POS."
  (unless (cl-find pos etherpad--pending-attr-changes
                   :key #'marker-position)
    (push (copy-marker pos) etherpad--pending-attr-changes)))

(defun etherpad--set-list-marker (pos list-attr start)
  "Set LIST-ATTR on the marker at POS from START."
  (add-text-properties pos (1+ pos)
                       (list 'etherpad-list list-attr
                             'etherpad-list-start start))
  (etherpad--note-pending-attr-change pos)
  (etherpad--tag-local-change pos (1+ pos))
  (etherpad--schedule-send))

(defun etherpad--list-replace-prefix (beg end list-attr start)
  "Replace the list prefix from BEG to END with a marker.
Preserving any LIST-ATTR and START of the line."
  (goto-char beg)
  (delete-region beg end)
  (let ((marker (point)))
    (insert "*")
    (etherpad--set-list-marker marker list-attr start)))

(defun etherpad--normalize-list-line (&optional origin-marker)
  "Convert list-like syntax on current line to an Etherpad list marker.
Optionally using ORIGIN-MARKER."
  (let* ((bol (line-beginning-position))
         (case-fold-search nil)
         (point-marker (or origin-marker (copy-marker (point))))
         (point-in-prefix nil)
         (other-bullets
          (cl-remove "*"
                     (cl-remove "" (delete-dups
                                    (list "•" (or etherpad-list-bullet "")))
                                :test #'equal)
                     :test #'equal))
         (other-re (and other-bullets (regexp-opt other-bullets))))
    (cl-labels
        ((convert (content-start list-attr start)
           (setq point-in-prefix
                 (and (>= (marker-position point-marker) bol)
                      (<= (marker-position point-marker) content-start)))
           (when point-in-prefix
             (setq etherpad--normalize-move-to bol))
           (etherpad--list-replace-prefix
            bol content-start list-attr start)
           t)
         (bullet-convert (marker content-start existing indented
                                 old-start separator skip)
           (unless (or skip (and existing (not indented) (not separator)))
             (let* ((level (if separator
                               (etherpad--list-level existing)
                             (etherpad--list-indent-level marker)))
                    (numbered (and existing
                                   (string-prefix-p "number" existing)))
                    (list-attr (if numbered
                                   (format "number%d" level)
                                 (format "bullet%d" level)))
                    (start (and numbered old-start)))
               (convert content-start list-attr start)))))
      (let ((converted
             (save-excursion
               (goto-char bol)
               (cond
                ((or (looking-at
                      "^\\([ \t]*\\)\\(\\*\\)[ \t]*\\(.*\\)$")
                     (and other-re
                          (looking-at
                           (format "^\\([ \t]*\\)\\(%s\\)[ \t]+\\(.*\\)$"
                                   other-re))))
                 (let* ((star (eq (char-after (match-beginning 2)) ?*))
                        (marker (match-beginning 2))
                        (content-start (match-beginning 3))
                        (content (match-string 3))
                        (existing (get-text-property marker 'etherpad-list))
                        (indented (> marker bol))
                        (old-start (get-text-property
                                    marker 'etherpad-list-start))
                        (separator
                         (and existing (not indented)
                              (save-excursion
                                (goto-char (1+ marker))
                                (looking-at "[ \t]+$"))))
                        (emphasis
                         (and star (not existing)
                              (or (string-prefix-p "*" content)
                                  (and (> (length content) 0)
                                       (string-suffix-p "*" content)
                                       (not (memq (char-after (1+ marker))
                                                  '(?\s ?\t)))))))
                        (non-list-marker
                         (and (not existing)
                              (or (etherpad--line-heading marker)
                                  (etherpad--line-image marker)))))
                   (bullet-convert marker content-start existing indented
                                   old-start separator
                                   (or non-list-marker
                                       (and (not existing) emphasis)))))
                ((looking-at
                  "^\\([ \t]*\\)\\([0-9]+\\(?:[.)][0-9]+\\)*[.)]\\)[ \t]+\\(.*\\)$")
                 (let* ((marker (match-beginning 2))
                        (content-start (match-beginning 3))
                        (parts (split-string (match-string 2) "[.)]+" t))
                        (start (string-to-number (car (last parts))))
                        (indent-level (etherpad--list-indent-level marker))
                        (level (if (> marker bol)
                                   indent-level
                                 (max indent-level (length parts)))))
                   (convert content-start
                            (format "number%d" level) start)))))))
        (when (and converted point-in-prefix)
          (goto-char (1+ bol)))
        converted))))

(defun etherpad--marker-properties (pos)
  "Return Etherpad attribute properties at POS for marker relocation."
  (let (props)
    (cl-loop for (key value) on (text-properties-at pos) by #'cddr
             when (or (memq key '(etherpad-author
                                  etherpad-list
                                  etherpad-list-start))
                      (and (symbolp key)
                           (string-prefix-p "etherpad-attr-"
                                            (symbol-name key))))
             do (progn
                  (push value props)
                  (push key props)))
    props))

(defun etherpad--relocate-line-marker ()
  "Move a displaced line marker on the current line back to line start."
  (let* ((bol (line-beginning-position))
         (eol (line-end-position))
         (pos (1+ bol)))
    (unless (etherpad--line-marker-p bol)
      (while (and (< pos eol)
                  (not (and (eq (char-after pos) ?*)
                            (etherpad--line-marker-p pos))))
        (cl-incf pos))
      (when (and (< pos eol)
                 (eq (char-after pos) ?*))
        (let ((props (etherpad--marker-properties pos))
              (point-marker (copy-marker (point))))
          (delete-region pos (1+ pos))
          (goto-char bol)
          (insert "*")
          (when props
            (add-text-properties bol (1+ bol) props))
          (etherpad--tag-local-change bol (1+ bol))
          (goto-char (marker-position point-marker)))))))

(defun etherpad--normalize-list-lines (beg end &optional no-convert)
  "Normalise list-like lines between BEG and END.
When NO-CONVERT is non-nil, only displaced list markers are reapired."
  (let ((end-marker (copy-marker end t))
        (point-marker (copy-marker (point)))
        (etherpad--normalize-move-to nil))
    (goto-char (max (point-min) beg))
    (beginning-of-line)
    (while (and (<= (point) end-marker) (not (eobp)))
      (unless no-convert
        (etherpad--normalize-list-line point-marker))
      (etherpad--relocate-line-marker)
      (forward-line 1))
    (if etherpad--normalize-move-to
        (goto-char (1+ etherpad--normalize-move-to))
      (goto-char (marker-position point-marker)))))

(defun etherpad--filter-buffer-substring (beg end &optional delete)
  "Return BEG to END with rendered line markers included as text.
Optionally, delete the region when DELETE is non-nil."
  (let ((text (buffer-substring beg end)))
    (when delete
      (delete-region beg end))
    (with-temp-buffer
      (insert text)
      (goto-char (point-min))
      (while (not (eobp))
        (when (etherpad--line-marker-p (point))
          (let ((display (get-text-property (point) 'display)))
            (cond
             ((stringp display)
              (delete-region (point) (1+ (point)))
              (insert display))
             ((etherpad--line-image (point))
              (delete-region (point) (1+ (point)))
              (insert "[image]")))))
        (forward-line 1))
      (buffer-substring-no-properties (point-min) (point-max)))))

(defun etherpad--collect-attr-changes ()
  "Return (NEW-INDEX . ATTRIBS) pairs for pending list level changes."
  (setq etherpad--pending-attr-changes
        (cl-remove-if-not #'marker-position etherpad--pending-attr-changes))
  (let (changes)
    (dolist (marker etherpad--pending-attr-changes)
      (let* ((pos (marker-position marker))
             (list-attr (get-text-property pos 'etherpad-list))
             (start (get-text-property pos 'etherpad-list-start)))
        (when list-attr
          (push (cons (1- pos)
                      (etherpad--sort-attrib-nums
                       (etherpad--list-attribs list-attr start t)))
                changes))))
    (cl-remove-duplicates (cl-sort changes #'< :key #'car)
                          :key #'car :from-end t)))

(defun etherpad--merge-adjacent-keeps (ops)
  "Merge adjacent keep OPS with identical attributes."
  (let (result)
    (dolist (op ops)
      (let ((last (car result)))
        (if (and last
                 (equal (nth 0 last) "keep")
                 (equal (nth 0 op) "keep")
                 (equal (nth 3 last) (nth 3 op)))
            (setf (nth 1 last) (+ (nth 1 last) (nth 1 op))
                  (nth 2 last) (+ (nth 2 last) (nth 2 op)))
          (push (copy-sequence op) result))))
    (nreverse result)))

(defun etherpad--apply-attr-changes-to-ops (ops new-text changes)
  "Apply list attribute CHANGES to OPS computed against NEW-TEXT.
CHANGES is an alist of (NEW-INDEX . ATTRIBS)."
  (let ((new-pos 0)
        (result nil))
    (cl-labels
        ((emit-keep (start end attrs)
           (when (> end start)
             (push (list "keep" (- end start)
                         (etherpad--count-newlines new-text start end)
                         attrs)
                   result))))
      (dolist (op ops)
        (pcase (nth 0 op)
          ("keep"
           (let* ((start new-pos)
                  (end (+ new-pos (nth 1 op)))
                  (points (cl-remove-if-not
                           (lambda (change)
                             (and (>= (car change) start)
                                  (< (car change) end)))
                           changes))
                  (cursor start))
             (dolist (change points)
               (let ((index (car change)))
                 (emit-keep cursor index nil)
                 (emit-keep index (1+ index) (cdr change))
                 (setq cursor (1+ index))))
             (emit-keep cursor end nil)
             (setq new-pos end)))
          ("insert"
           (cl-incf new-pos (nth 1 op))
           (push op result))
          ("delete" (push op result))))
      (let ((cursor new-pos))
        (dolist (change (cl-remove-if-not
                         (lambda (change) (>= (car change) new-pos))
                         changes))
          (let ((index (car change)))
            (emit-keep cursor index nil)
            (emit-keep index (1+ index) (cdr change))
            (setq cursor (1+ index))))))
    (let ((result (etherpad--merge-adjacent-keeps (nreverse result))))
      (when (and result
                 (equal (nth 0 (car (last result))) "keep")
                 (null (nth 3 (car (last result)))))
        (setq result (butlast result)))
      result)))

(defun etherpad--change-list-level (delta)
  "Change the current list item level by DELTA."
  (let* ((bol (line-beginning-position))
         (list-attr (get-text-property bol 'etherpad-list)))
    (when list-attr
      (let* ((level (etherpad--list-level list-attr))
             (new-level (max 1 (min 9 (+ level delta))))
             (numbered (string-prefix-p "number" list-attr))
             (new-attr (format "%s%d" (if numbered "number" "bullet")
                               new-level)))
        (unless (= level new-level)
          (put-text-property bol (1+ bol) 'etherpad-list new-attr)
          (etherpad--note-pending-attr-change bol)
          (etherpad--refresh-display)
          (etherpad--schedule-send)
          t)))))

(defun etherpad--displayed-list-number (bol)
  "Return the displayed number of the list item at BOL."
  (let ((display (get-text-property bol 'display)))
    (if (and (stringp display)
             (string-match "\\([0-9]+\\)\\. \\'" display))
        (string-to-number (match-string 1 display))
      (or (get-text-property bol 'etherpad-list-start) 1))))

(defun etherpad--renumber-numbered-list (level next)
  "Renumber following numbered items at LEVEL starting from NEXT."
  (save-excursion
    (forward-line 1)
    (let ((done nil))
      (while (and (not done) (not (eobp)))
        (let* ((bol (line-beginning-position))
               (list-attr (get-text-property bol 'etherpad-list))
               (item-level (and list-attr
                                (etherpad--list-level list-attr))))
          (cond
           ((not list-attr)
            (setq done t))
           ((and item-level (< item-level level))
            (setq done t))
           ((and (= item-level level)
                 (string-prefix-p "number" list-attr))
            (unless (equal (get-text-property bol 'etherpad-list-start)
                           next)
              (put-text-property bol (1+ bol)
                                 'etherpad-list-start next)
              (etherpad--note-pending-attr-change bol))
            (cl-incf next))))
        (forward-line 1)))))

(defun etherpad--continue-list-item ()
  "Continue the current list item, or exit/outdent an empty one."
  (let* ((bol (line-beginning-position))
         (list-attr (get-text-property bol 'etherpad-list))
         (content (buffer-substring-no-properties
                   (1+ bol) (line-end-position)))
         (numbered (string-prefix-p "number" list-attr))
         (level (etherpad--list-level list-attr)))
    (if (string-blank-p content)
        (if (> level 1)
            (etherpad--change-list-level -1)
          (let ((inhibit-modification-hooks t))
            (delete-region bol (line-end-position))
            (goto-char bol)
            (etherpad--refresh-display)
            (etherpad--schedule-send)))
      (let ((new-attr (format "%s%d" (if numbered "number" "bullet")
                              level))
            (new-start (and numbered
                            (1+ (etherpad--displayed-list-number bol))))
            (insert-pos (point)))
        (let ((inhibit-modification-hooks t))
          (goto-char insert-pos)
          (insert "\n")
          (let ((marker (point)))
            (insert "*")
            (etherpad--set-list-marker marker new-attr new-start)
            (etherpad--tag-local-change insert-pos (1+ insert-pos))
            (goto-char (1+ marker)))
          (when numbered
            (etherpad--renumber-numbered-list
             level (1+ new-start))))
        (etherpad--refresh-display)
        (etherpad--schedule-send)))))

(defun etherpad--ret ()
  "Continue the current list item, or insert a newline."
  (interactive)
  (let ((bol (line-beginning-position)))
    (if (and (not (use-region-p))
             (get-text-property bol 'etherpad-list)
             (eq (char-after bol) ?*)
             (> (point) bol))
        (etherpad--continue-list-item)
      (newline))))

(defun etherpad--make-list-item ()
  "Convert the current line into a bullet list item with indentation."
  (let* ((bol (line-beginning-position))
         (content-start (save-excursion
                          (goto-char bol)
                          (skip-chars-forward " \t")
                          (point)))
         (level (etherpad--list-indent-level content-start))
         (at-start (<= (point) content-start)))
    (if at-start
        (progn
          (etherpad--list-replace-prefix
           bol content-start (format "bullet%d" level) nil)
          (goto-char (1+ bol)))
      (save-excursion
        (etherpad--list-replace-prefix
         bol content-start (format "bullet%d" level) nil)))))

(defun etherpad--indent-list (delta convert)
  "Indent the current list item by DELTA.
If CONVERT is non-nil, a plain line is converted to a list item.
Falls back to `indent-for-tab-command'."
  (cond
   ((use-region-p)
    (indent-for-tab-command))
   ((get-text-property (line-beginning-position) 'etherpad-list)
    (etherpad--change-list-level delta))
   ((and (etherpad--line-marker-p (line-beginning-position))
         (not (get-text-property (line-beginning-position) 'etherpad-list)))
    nil)
   ((and convert
         (string-blank-p
          (buffer-substring-no-properties (line-beginning-position) (point))))
    (let ((inhibit-modification-hooks t))
      (unless (etherpad--normalize-list-line)
        (etherpad--make-list-item))
      (etherpad--refresh-display)
      (etherpad--schedule-send)))
   (t
    (indent-for-tab-command))))

(defun etherpad--tab ()
  "Indent the current list item, or convert the line into a list item."
  (interactive)
  (etherpad--indent-list 1 t))

(defun etherpad--backtab ()
  "Outdent the current list item, or indent text as usual."
  (interactive)
  (etherpad--indent-list -1 nil))

(defun etherpad--buffer-text ()
  "Return buffer contents without text properties."
  (buffer-substring-no-properties (point-min) (point-max)))

(defun etherpad--buffer-text-normalized ()
  "Return buffer contents, ensuring a final newline."
  (etherpad--ensure-trailing-newline (etherpad--buffer-text)))

(defun etherpad--apply-remote-change (cs rev)
  "Merge remote changeset CS with revision REV into local state.
Return non-nil on success, nil if CS is out of sync (caller should resync)."
  (let* ((cs-old-len (alist-get 'old-len cs))
         (raw-buf-text (etherpad--buffer-text)))
    (if (and (not etherpad--awaiting-ack)
             (null etherpad--inflight-changeset)
             (equal cs-old-len (length raw-buf-text))
             (equal raw-buf-text etherpad--base-text))
        ;; If buffer and base text are identical CS can be applied in place
        (condition-case err
            (progn
              (etherpad--apply-cs-in-buffer
               (alist-get 'ops cs)
               (or (alist-get 'char-bank cs) ""))
              (let ((new-text (etherpad--buffer-text)))
                (unless (string-suffix-p "\n" new-text)
                  (with-silent-modifications
                    (save-excursion
                      (goto-char (point-max))
                      (insert "\n")))
                  (setq new-text (etherpad--buffer-text)))
                (setq etherpad--base-text new-text))
              (when (numberp rev)
                (setq etherpad--rev rev))
              t)
          (error
           (message "etherpad: applying remote change failed: %S" err)
           nil))
      ;; Local edits and/or in-flight changeset that needs merging
      (let* ((submitted (and etherpad--awaiting-ack
                             etherpad--inflight-changeset))
             (submitted-proj (if submitted
                                 (etherpad--apply-changeset-to-string
                                  submitted etherpad--base-text)
                               etherpad--base-text))
             (submitted-proj-len (and submitted-proj
                                      (length submitted-proj)))
             (submitted-valid (consp submitted))
             (base-len (length (or etherpad--base-text "")))
             (buf-text (etherpad--ensure-trailing-newline raw-buf-text))
             (submitted-at-base (and submitted-valid (= cs-old-len base-len)))
             (submitted-at-proj (and submitted-valid submitted-proj-len
                                     (= cs-old-len submitted-proj-len)))
             (user (and (stringp submitted-proj)
                        buf-text
                        (not (equal submitted-proj buf-text))
                        (etherpad--make-changeset submitted-proj buf-text)))
             ;; CS is computed against base-text B or the projection S(B)
             ;; oldLen can be used to check if server already has the changes
             (cs-for-buffer
              (cond
               (submitted-at-base (etherpad--follow submitted cs t))
               (submitted-at-proj cs)
               ((and (not submitted) (= cs-old-len base-len)) cs)))
             (post (if (and cs-for-buffer user)
                       (etherpad--follow user cs-for-buffer nil)
                     cs-for-buffer)))
        (unless (equal raw-buf-text buf-text)
          (with-silent-modifications
            (save-excursion
              (goto-char (point-max))
              (insert "\n"))))
        (if (not post)
            (progn
              (when (and submitted (not submitted-proj))
                (message "etherpad: cannot project in-flight changeset. resyncing"))
              (etherpad--clear-inflight)
              nil)
          (let ((applied
                 (condition-case err
                     (progn
                       (etherpad--apply-cs-in-buffer
                        (alist-get 'ops post)
                        (or (alist-get 'char-bank post) ""))
                       t)
                   (error (message
                           "etherpad: merge of remote change failed: %S" err)
                          nil))))
            (when applied
              (cond
               (submitted-at-proj
                (setq etherpad--base-text
                      (etherpad--apply-changeset-to-string
                       cs submitted-proj))
                (etherpad--cancel-ack-timer)
                (etherpad--clear-inflight)
                (setq etherpad--inflight-attr-changes nil))
               (submitted-at-base
                (setq etherpad--base-text
                      (etherpad--apply-changeset-to-string
                       cs etherpad--base-text)
                      etherpad--inflight-changeset
                      (etherpad--follow cs submitted nil)))
               ((not submitted)
                (setq etherpad--base-text
                      (etherpad--apply-changeset-to-string
                       cs etherpad--base-text))))
              (when (numberp rev)
                (setq etherpad--rev rev)))
            applied))))))

(defun etherpad--apply-changeset-to-string (cs text)
  "Apply changeset CS to string TEXT (and ensure trailing newline)."
  (when (and cs (listp cs) (stringp text))
    (let ((old-len (alist-get 'old-len cs)))
      (unless (or (not old-len) (equal old-len (length text)))
        (message
         "etherpad: WARN applying CS to string old-len=%d but text has %d chars"
         old-len (length text))))
    (etherpad--ensure-trailing-newline
     (etherpad--apply-cs-core text (alist-get 'ops cs)
                              (or (alist-get 'char-bank cs) "")))))

(defun etherpad--apply-cs-in-buffer (ops char-bank)
  "Apply OPS and CHAR-BANK to the current buffer in place.
Modifications are silent, any edits use `delete-region'/`insert', so buffer
state should stay consistent."
  (with-silent-modifications
    (save-excursion
      (goto-char (point-min))
      (let ((bank 0)
            (bank-len (length char-bank)))
        (dolist (op ops)
          (pcase (nth 0 op)
            ("keep"
             (let ((end (min (+ (point) (nth 1 op)) (point-max))))
               (when-let* ((props (etherpad--resolve-attrib-props
                                   (nth 3 op))))
                 (add-text-properties (point) end props))
               (goto-char end)))
            ("delete"
             (let ((end (min (+ (point) (nth 1 op)) (point-max))))
               (when (> end (point)) (delete-region (point) end))))
            ("insert"
             (let* ((end (min (+ bank (nth 1 op)) bank-len))
                    (start (point)))
               (insert (substring char-bank bank end))
               (when-let* ((props (etherpad--resolve-attrib-props (nth 3 op))))
                 (add-text-properties start (point) props))
               (setq bank end)))))
        (etherpad--refresh-display)))))


;;; Operational transform

(defun etherpad--copy-ops (changeset)
  "Return mutable copies of CHANGESET's ops."
  (vconcat (mapcar (lambda (op)
                     (vector (nth 0 op) (nth 1 op) (nth 2 op) (nth 3 op)))
                   (alist-get 'ops changeset))))

(defun etherpad--attribs-contain-p (attribs key value)
  "Return non-nil if ATTRIBS contains attribute (KEY . VALUE)."
  (cl-some (lambda (num)
             (let ((kv (etherpad--attrib-key-value num)))
               (and kv (equal (car kv) key) (equal (cdr kv) value))))
           attribs))

(defun etherpad--follow-attribs (att1 att2)
  "Return attribute changes to apply after ATT1 that also apply ATT2.
ATT1 and ATT2 are lists of attribute pool numbers. Based on Etherpad's
`followAttributes', i.e. start from ATT2's changes and drop any whose
key is also changed by ATT1 with a lexically earlier or equal value."
  (if (or (null att2) (null etherpad--apool))
      nil
    (if (null att1)
        att2
      (let (atts)
        (dolist (num att2)
          (let ((kv (etherpad--attrib-key-value num)))
            (when kv
              (setq atts (cons kv (assoc-delete-all (car kv) atts))))))
        (dolist (num att1)
          (let* ((kv (etherpad--attrib-key-value num))
                 (other (and kv (assoc (car kv) atts))))
            (when (and other
                       (not (string< (cdr other) (cdr kv))))
              (setq atts (assoc-delete-all (car kv) atts)))))
        (etherpad--sort-attrib-nums
         (delq nil (mapcar (lambda (pair)
                             (etherpad--pool-attrib-num (car pair) (cdr pair)))
                           atts)))))))

(defun etherpad--follow (cs1 cs2 reverse)
  "Transpose changeset CS2 so it can be applied after CS1.

Ref. Etherpad `Changeset.follow (cs1, cs2, reverseInsertOrder, pool)'
CS1 and CS2 are computed against the same source text and the result is
computed against CS1 output.

Concurrent inserts at the same position are ordered the same way as Etherpad,
an insert whose first character is a newline goes after one that is not,
otherwise REVERSE decides (nil keeps CS1 insert first)."
  (let* ((ops1 (etherpad--copy-ops cs1))
         (ops2 (etherpad--copy-ops cs2))
         (bank1 (or (alist-get 'char-bank cs1) ""))
         (bank2 (or (alist-get 'char-bank cs2) ""))
         (bank1-len (length bank1))
         (bank2-len (length bank2))
         (n1 (length ops1))
         (n2 (length ops2))
         (i1 0) (i2 0) (cpos1 0) (cpos2 0)
         (op1 (and (> n1 0) (aref ops1 0)))
         (op2 (and (> n2 0) (aref ops2 0)))
         (out nil) (oldpos 0) (newlen 0) (done nil))
    (cl-labels
        ((advance ()
           (while (and op1 (equal (aref op1 0) ""))
             (cl-incf i1)
             (setq op1 (and (< i1 n1) (aref ops1 i1))))
           (while (and op2 (equal (aref op2 0) ""))
             (cl-incf i2)
             (setq op2 (and (< i2 n2) (aref ops2 i2))))
           (unless op1 (setq op1 (vector "" 0 0 nil)))
           (unless op2 (setq op2 (vector "" 0 0 nil))))
         (emit (code count lines attribs)
           (when (and code (not (equal code "")) (> count 0))
             (pcase code
               ("keep" (cl-incf oldpos count) (cl-incf newlen count))
               ("delete" (cl-incf oldpos count))
               ("insert" (cl-incf newlen count)))
             (let ((last (car out)))
               (if (and last (equal (aref last 0) code)
                        (equal (aref last 3) attribs)
                        ;; A multiline op ends at a line boundary
                        ;; (ref: MergingOpAssembler)
                        (or (> lines 0) (= (aref last 2) 0)))
                   (setf (aref last 1) (+ (aref last 1) count)
                         (aref last 2) (+ (aref last 2) lines))
                 (push (vector code count lines attribs) out)))))
         (peek (bank pos len)
           (and (< pos len) (aref bank pos)))
         (consume (op count lines)
           (cl-decf (aref op 1) count)
           (cl-decf (aref op 2) lines)
           (when (= (aref op 1) 0)
             (aset op 0 ""))))
      (while (not done)
        (advance)
        (let ((c1 (aref op1 0))
              (c2 (aref op2 0)))
          (cond ((and (equal c1 "") (equal c2 ""))
                 (setq done t))
                ((or (equal c1 "insert") (equal c2 "insert"))
                 (let ((which
                        (cond
                         ((not (equal c2 "insert")) 1)
                         ((not (equal c1 "insert")) 2)
                         (t
                          (let ((first1 (etherpad--attribs-contain-p
                                         (aref op1 3) "insertorder" "first"))
                                (first2 (etherpad--attribs-contain-p
                                         (aref op2 3) "insertorder" "first"))
                                (f1 (peek bank1 cpos1 bank1-len))
                                (f2 (peek bank2 cpos2 bank2-len)))
                            (cond ((and first1 (not first2)) 1)
                                  ((and first2 (not first1)) 2)
                                  ((and (eq f1 ?\n) (not (eq f2 ?\n))) 2)
                                  ((and (not (eq f1 ?\n)) (eq f2 ?\n)) 1)
                                  (reverse 2)
                                  (t 1)))))))
                   (if (= which 1)
                       (progn
                         (cl-incf cpos1 (aref op1 1))
                         (emit "keep" (aref op1 1) (aref op1 2) nil)
                         (aset op1 0 ""))
                     (cl-incf cpos2 (aref op2 1))
                     (emit "insert" (aref op2 1) (aref op2 2) (aref op2 3))
                     (aset op2 0 ""))))
                ((equal c1 "delete")
                 (cond ((equal c2 "")
                        (aset op1 0 ""))
                       ((<= (aref op1 1) (aref op2 1))
                        (consume op2 (aref op1 1) (aref op1 2))
                        (aset op1 0 ""))
                       (t
                        (consume op1 (aref op2 1) (aref op2 2))
                        (aset op2 0 ""))))
                ((equal c2 "delete")
                 (cond ((equal c1 "")
                        (emit "delete" (aref op2 1) (aref op2 2) (aref op2 3))
                        (aset op2 0 ""))
                       ((<= (aref op2 1) (aref op1 1))
                        (emit "delete" (aref op2 1) (aref op2 2) (aref op2 3))
                        (consume op1 (aref op2 1) (aref op2 2))
                        (aset op2 0 ""))
                       (t
                        (emit "delete" (aref op1 1) (aref op1 2) (aref op2 3))
                        (consume op2 (aref op1 1) (aref op1 2))
                        (aset op1 0 ""))))
                ((equal c1 "")
                 (emit (aref op2 0) (aref op2 1) (aref op2 2) (aref op2 3))
                 (aset op2 0 ""))
                ((equal c2 "")
                 (aset op1 0 ""))
                (t
                 (let ((attribs (etherpad--follow-attribs
                                 (aref op1 3) (aref op2 3))))
                   (if (<= (aref op1 1) (aref op2 1))
                       (progn
                         (emit "keep" (aref op1 1) (aref op1 2) attribs)
                         (consume op2 (aref op1 1) (aref op1 2))
                         (aset op1 0 ""))
                     (emit "keep" (aref op2 1) (aref op2 2) attribs)
                     (consume op1 (aref op2 1) (aref op2 2))
                     (aset op2 0 "")))))))
      (let* ((oldlen-out (+ (alist-get 'old-len cs1)
                            (alist-get 'net-delta cs1)))
             (final-newlen (+ newlen
                              (- oldlen-out oldpos))))
        ;; trailing keeps are implicit and must not be serialized
        (while (and out
                    (equal (aref (car out) 0) "keep")
                    (null (aref (car out) 3)))
          (setq out (cdr out)))
        ;; assemble return alist
        `((old-len . ,oldlen-out)
          (net-delta . ,(- final-newlen oldlen-out))
          (ops . ,(mapcar (lambda (v) (append v nil)) (nreverse out)))
          (char-bank . ,bank2))))))


;;; Changeset generation

(defun etherpad--canonical-multiline (opcode text attribs)
  "Return canonical OPCODE ops covering TEXT with ATTRIBS.
An op that spans newlines must end at a line boundary, if a seqeunce contains
a newline but does not end with one, split at the last newline."
  (let* ((len (length text))
         (last-nl (cl-position ?\n text :from-end t)))
    (if (and last-nl (< (1+ last-nl) len))
        (list (list opcode (1+ last-nl)
                    (etherpad--count-newlines text 0 (1+ last-nl)) attribs)
              (list opcode (- len (1+ last-nl)) 0 attribs))
      (list (list opcode len (etherpad--count-newlines text) attribs)))))

(defun etherpad--make-insert-ops (text start attribs-fn)
  "Return insert ops for TEXT beginning at START in the new text.
ATTRIBS-FN resolves a position in the new text and returns attribute numbers.
Text with identical attributes is grouped then split at line boundaries."
  (let ((ops nil)
        (pos 0)
        (len (length text)))
    (while (< pos len)
      (let* ((attrs (funcall attribs-fn (+ start pos)))
             (end (1+ pos)))
        (while (and (< end len)
                    (equal attrs (funcall attribs-fn (+ start end))))
          (cl-incf end))
        (dolist (op (etherpad--canonical-multiline
                     "insert" (substring text pos end) attrs))
          (push op ops))
        (setq pos end)))
    (nreverse ops)))

(defun etherpad--make-changeset (old-text new-text &optional author-num attribs-fn)
  "Build a changeset alist transforming OLD-TEXT into NEW-TEXT.
If AUTHOR-NUM is given, insert ops will use it for the author attribute.
If ATTRIBS-FN is given, it is called with each inserted character's position in
NEW-TEXT and returns an attribute number for the character."
  (let* ((old-len (length old-text))
         (new-len (length new-text))
         (limit (min old-len new-len))
         (prefix 0)
         (suffix 0))
    (while (and (< prefix limit)
                (= (aref old-text prefix)
                   (aref new-text prefix)))
      (cl-incf prefix))
    (while (and (< (+ prefix suffix) old-len)
                (< (+ prefix suffix) new-len)
                (= (aref old-text (- old-len suffix 1))
                   (aref new-text (- new-len suffix 1))))
      (cl-incf suffix))
    (let* ((deleted (substring old-text prefix (- old-len suffix)))
           (inserted (substring new-text prefix (- new-len suffix)))
           (del-len (length deleted))
           (ins-len (length inserted))
           (ops nil))
      (when (> prefix 0)
        (dolist (op (etherpad--canonical-multiline
                     "keep" (substring old-text 0 prefix) nil))
          (push op ops)))
      (when (> del-len 0)
        (dolist (op (etherpad--canonical-multiline "delete" deleted nil))
          (push op ops)))
      (when (> ins-len 0)
        (dolist (op (if attribs-fn
                        (etherpad--make-insert-ops inserted prefix attribs-fn)
                      (etherpad--canonical-multiline
                       "insert" inserted
                       (and author-num (list author-num)))))
          (push op ops)))
      (list (cons 'old-len old-len)
            (cons 'net-delta (- new-len old-len))
            (cons 'ops (nreverse ops))
            (cons 'char-bank inserted)))))

(defconst etherpad--line-level-attributes
  '("lmkr" "heading" "img" "insertorder" "align" "indent")
  "Attribute names that belong to a line marker, not inserted text.")

(defun etherpad--inline-attribs-at (props)
  "Return inline attribute (KEY . VALUE) pairs from text property plist PROPS."
  (let ((prefix "etherpad-attr-")
        result)
    (cl-loop for (key value) on props by #'cddr
             when (and (symbolp key)
                       (string-prefix-p prefix (symbol-name key))
                       (stringp value)
                       (not (string-empty-p value)))
             do (let ((name (substring (symbol-name key) (length prefix))))
                  (unless (member name etherpad--line-level-attributes)
                    (push (cons name value) result))))
    (nreverse result)))

(defun etherpad--local-insert-attribs (pos author-num)
  "Return attribute numbers for character at buffer POS with AUTHOR-NUM."
  (let* ((props (and (<= pos (point-max))
                     (text-properties-at pos)))
         (marker (and (< pos (point-max))
                      (eq (char-after pos) ?*)
                      (save-excursion
                        (goto-char pos)
                        (bolp))))
         (list-attr (and marker (plist-get props 'etherpad-list)))
         (start (and marker (plist-get props 'etherpad-list-start)))
         (inline (etherpad--inline-attribs-at props)))
    (etherpad--sort-attrib-nums
     (delq nil
           (append
            (list author-num)
            (when list-attr
              (etherpad--list-attribs list-attr start))
            (mapcar (lambda (pair)
                      (etherpad--ensure-attrib-num (car pair) (cdr pair)))
                    inline))))))

(defun etherpad--compute-pending-changeset ()
  "Return diff from base text to local buffer, or nil if unchanged."
  (let* ((new-text (etherpad--buffer-text-normalized))
         (text-changed (and etherpad--base-text
                            (not (string= etherpad--base-text new-text)))))
    (when (and etherpad--base-text
               (or text-changed etherpad--pending-attr-changes))
      (setq etherpad--apool (etherpad--apool-with-author))
      (let* ((author (etherpad--resolve-attrib-num))
             (changes (etherpad--collect-attr-changes))
             (cs (when (or text-changed changes)
                   (etherpad--make-changeset
                    etherpad--base-text new-text author
                    (lambda (pos)
                      (etherpad--local-insert-attribs
                       (1+ pos) author))))))
        (when (and cs changes)
          (setf (alist-get 'ops cs)
                (etherpad--apply-attr-changes-to-ops
                 (alist-get 'ops cs) new-text changes)))
        cs))))


;;; Local edit tracking

(defun etherpad--tag-local-diff (old-text)
  "Tag buffer text differing from OLD-TEXT with the local author.
If OLD-TEXT is nil, the whole buffer is tagged only if local edits were made
before the author ID was available."
  (when (stringp etherpad--author-id)
    (if (not (stringp old-text))
        (when etherpad--untagged-local-edits
          (etherpad--tag-local-change (point-min) (point-max)))
      (let ((new-text (etherpad--buffer-text))
            (pos 1))
        (unless (equal old-text new-text)
          (dolist (op (alist-get 'ops
                                 (etherpad--make-changeset old-text new-text)))
            (pcase (nth 0 op)
              ("keep" (cl-incf pos (nth 1 op)))
              ("delete" nil)
              ("insert"
               (let ((end (+ pos (nth 1 op))))
                 (etherpad--tag-local-change pos end)
                 (setq pos end))))))))
    (setq etherpad--untagged-local-edits nil)))

(defun etherpad--tag-local-change (beg end)
  "Tag local text between BEG and END with the local author."
  (when (and (stringp etherpad--author-id) (< beg end))
    (with-silent-modifications
      (add-text-properties beg end
                           (list 'etherpad-author etherpad--author-id)))))

(defun etherpad--after-change (beg end _pre-len)
  "Tag the region from BEG to END and schedule a send after a local edit."
  (unless (stringp etherpad--author-id)
    (setq etherpad--untagged-local-edits t))
  ;; lists
  (let ((beg-marker (copy-marker beg))
        (end-marker (copy-marker end t)))
    (let ((inhibit-modification-hooks t))
      (etherpad--normalize-list-lines
       beg end (not etherpad-auto-normalize-lists)))
    (etherpad--tag-local-change beg-marker end-marker)
    (etherpad--refresh-display))
  ;; edit window timing
  (when (and etherpad-fixed-commit-window
             (not etherpad--connecting)
             (etherpad--live-p))
    (unless etherpad--commit-window-opened-at
      (setq etherpad--commit-window-opened-at (float-time))))
  (unless (or etherpad--connecting (not (etherpad--live-p))
              etherpad--awaiting-ack)
    (etherpad--schedule-send)))


;;; Send scheduling

(defun etherpad--commit-window-due-p ()
  "Return non-nil if the fixed commit window has elapsed."
  (and etherpad--commit-window-opened-at
       (>= (float-time)
           (+ etherpad--commit-window-opened-at
              (/ etherpad-commit-window-time 1000.0)))))

(defun etherpad--schedule-fixed-commit-window ()
  "Schedule next fixed-cadence outbound commit."
  (unless (or etherpad--awaiting-ack
              (timerp etherpad--commit-window-timer))
    (unless etherpad--commit-window-opened-at
      (setq etherpad--commit-window-opened-at (float-time)))
    (let* ((window (/ etherpad-commit-window-time 1000.0))
           (due (+ etherpad--commit-window-opened-at window)))
      (etherpad--run-buffer-timer
       'etherpad--commit-window-timer
       (max 0.0 (- due (float-time)))
       #'etherpad--try-send-pending))))

(defun etherpad--schedule-send ()
  "Schedule a send of any pending changes."
  (if etherpad-fixed-commit-window
      (etherpad--schedule-fixed-commit-window)
    (etherpad--run-buffer-timer
     'etherpad--send-timer (/ etherpad-idle-batch-ms 1000.0)
     #'etherpad--try-send-pending t)
    (unless etherpad--max-batch-timer
      (etherpad--run-buffer-timer
       'etherpad--max-batch-timer (/ etherpad-max-batch-ms 1000.0)
       #'etherpad--try-send-pending))))

(defun etherpad--try-send-pending ()
  "Compute and send any pending changeset unless awaiting an ack.
If `etherpad-fixed-commit-window' is enabled, wait until window has elapsed."
  (etherpad--clear-timer 'etherpad--send-timer)
  (when (and (not etherpad--awaiting-ack) (etherpad--live-p))
    (etherpad--clear-timer 'etherpad--max-batch-timer)
    (let ((cs (etherpad--compute-pending-changeset)))
      (cond ((and cs etherpad-fixed-commit-window
                  (not (etherpad--commit-window-due-p)))
             (etherpad--schedule-fixed-commit-window))
            (cs (setq etherpad--awaiting-ack t
                      etherpad--inflight-changeset cs
                      etherpad--inflight-attr-changes
                      etherpad--pending-attr-changes
                      etherpad--pending-attr-changes nil)
                (condition-case err
                    (let* ((prepared (etherpad--prepare-for-wire cs))
                           (wire-cs (car prepared)))
                      (etherpad--send-changeset-wire
                       (etherpad--serialize-changeset
                        (alist-get 'old-len wire-cs)
                        (alist-get 'net-delta wire-cs)
                        (alist-get 'ops wire-cs)
                        (or (alist-get 'char-bank wire-cs) ""))
                       (cdr prepared))
                      (when etherpad-fixed-commit-window
                        (setq etherpad--commit-window-opened-at nil))
                      (when (and etherpad--awaiting-ack
                                 (etherpad--live-p))
                        (etherpad--start-ack-timer)))
                  (error
                   (etherpad--cancel-ack-timer)
                   (etherpad--restore-inflight-attr-changes)
                   (etherpad--clear-inflight)
                   (message "etherpad: send error: %S" err)
                   (when (etherpad--live-p)
                     (when etherpad-fixed-commit-window
                       (setq etherpad--commit-window-opened-at nil))
                     (etherpad--schedule-send)))))
            (etherpad-fixed-commit-window
             (setq etherpad--commit-window-opened-at nil))))))

(defun etherpad--send-changeset-wire (wire pool)
  "Send serialized changeset WIRE with attribute POOL as USER_CHANGES."
  (when etherpad-debug-cs
    (message "etherpad-debug-cs: CS=%S rev=%s"
             wire (or etherpad--rev "?")))
  (when etherpad-debug
    (message "etherpad-debug: SEND CS wire=%S baseRev=%s baseLen=%d bufLen=%d"
             wire (or etherpad--rev "?") (length (or etherpad--base-text ""))
             (buffer-size)))
  (etherpad--send-sio
   "message"
   `((component . "pad")
     (type . "COLLABROOM")
     (data . ((type . "USER_CHANGES")
              (baseRev . ,(or etherpad--rev 0))
              (changeset . ,wire)
              (apool . ,pool))))))


;;; Connection lifecycle

(defconst etherpad--token-regexp
  "^\\(?:#HttpOnly_\\)?[^\t]*\t[^\t]*\t[^\t]*\t[^\t]*\t[0-9]+\ttoken\t\\([^\t\r\n]+\\)$")

(defun etherpad--resolve-pad-url (url)
  "Return URL after following any HTTP redirects, falling back to URL.
Redirects can change the pad ID, the canonical URL is used to connect.
Uses curl. see `etherpad--fetch-token'."
  (condition-case nil
      (let ((effective
             (with-temp-buffer
               (when (eq 0 (call-process
                            "curl" nil t nil
                            "-s" "-L" "-o" "/dev/null"
                            "-w" "%{url_effective}"
                            "--connect-timeout" "3" "--max-time" "5"
                            url))
                 (string-trim (buffer-string))))))
        (if (and effective (string-match-p "\\`https?://" effective))
            effective
          url))
    (error url)))

(defun etherpad--fetch-token (server-url pad-id)
  "Return author token for SERVER-URL and PAD-ID, or nil.
Fetches and extracts the `token' cookie using curl, following any redirects."
  (let ((cookie-file (make-temp-file "etherpad-cookies")))
    (unwind-protect
        (let ((status (condition-case nil
                          (call-process
                           "curl" nil nil nil "-s" "-L"
                           "--connect-timeout" "3" "--max-time" "5"
                           "-c" cookie-file
                           (etherpad--pad-url server-url pad-id))
                        (error nil))))
          (when (and (integerp status) (zerop status)
                     (file-exists-p cookie-file))
            (with-temp-buffer
              (insert-file-contents cookie-file)
              (goto-char (point-min))
              (when (re-search-forward etherpad--token-regexp nil t)
                (string-trim (match-string 1))))))
      (when (file-exists-p cookie-file)
        (delete-file cookie-file)))))

;;;###autoload
(defun etherpad-connect (pad-url)
  "Connect to the Etherpad pad at PAD-URL (following any redirects).
Prompts for an author name if `etherpad-author-name' is nil."
  (interactive (list (etherpad--resolve-pad-url
                      (read-string "Etherpad URL: "
                                   etherpad-default-server nil nil t))))
  (let* ((parsed (etherpad--parse-pad-url pad-url))
         (server (car parsed))
         (pad-id (cdr parsed))
         (buf (get-buffer-create (format "*etherpad:%s*" pad-id)))
         (name (or etherpad-author-name
                   (buffer-local-value 'etherpad--author-name buf)
                   (read-string "Author name: " (user-login-name) nil nil t))))
    (switch-to-buffer buf)
    (etherpad-mode)
    (etherpad--cancel-timers)
    (when (or etherpad--ws (etherpad--live-p))
      (etherpad-disconnect))
    (setq etherpad--server-url server
          etherpad--pad-id pad-id
          etherpad--author-name name
          etherpad--user-disconnected nil
          etherpad--connecting t)
    (message "etherpad: connecting to %s..." pad-url)
    (unless etherpad--token
      (condition-case nil
          (when-let* ((fetched (etherpad--fetch-token server pad-id)))
            (setq etherpad--token fetched))
        (error nil)))
    (condition-case err
        (let ((buf (current-buffer)))
          (setq etherpad--ws
                (websocket-open
                 (etherpad--ws-url server)
                 :on-open (lambda (ws)
                            (with-current-buffer buf
                              (etherpad--on-open ws)))
                 :on-message (lambda (ws frame)
                               (with-current-buffer buf
                                 (etherpad--on-message ws frame)))
                 :on-close (lambda (ws)
                             (with-current-buffer buf
                               (etherpad--on-close ws)))
                 :on-error (lambda (ws kind error)
                             (with-current-buffer buf
                               (etherpad--on-error ws kind error)))))
          (etherpad--start-connect-timer))
      (error
       (setq etherpad--ws nil
             etherpad--connecting nil)
       (etherpad--stop-connecting-animation)
       (message "etherpad: WebSocket failed: %S" err)
       (etherpad--schedule-reconnect)))
    (add-hook 'after-change-functions #'etherpad--after-change nil t)
    (message "etherpad: WebSocket connecting...")))


;;; Major mode

(defvar etherpad-mode-map
  (let ((map (make-sparse-keymap)))
    (keymap-set map "C-c C-c"   #'etherpad-connect)
    (keymap-set map "C-c C-r"   #'etherpad-reconnect)
    (keymap-set map "C-c C-l"   #'etherpad-disconnect)
    (keymap-set map "C-c C-u"   #'etherpad-list-users)
    (keymap-set map "C-c C-w"   #'etherpad-who-here)
    (keymap-set map "C-c C-e"   #'etherpad-export)
    (keymap-set map "C-c C-s"   #'etherpad-check-sync)
    (keymap-set map "C-c C-f"   #'etherpad-toggle-author-colors)
    (keymap-set map "TAB"       #'etherpad--tab)
    (keymap-set map "<backtab>" #'etherpad--backtab)
    (keymap-set map "RET"       #'etherpad--ret)
    (keymap-set map "C-m"       #'etherpad--ret)
    map)
  "Keymap for `etherpad-mode'.")

;;;###autoload
(define-derived-mode etherpad-mode text-mode "Etherpad"
  "Major mode for collaborative editing via Etherpad.

Commands:
  \\[etherpad-connect]     Connect to a pad (url)
  \\[etherpad-reconnect]   Reconnect the current pad
  \\[etherpad-disconnect]  Disconnect
  \\[etherpad-list-users]  List connected users
  \\[etherpad-export]      Export the pad (etherpad/txt/html/pdf)"
  :group 'etherpad
  (setq-local header-line-format " etherpad: [not connected]")
  (setq-local mode-line-process '(:eval (etherpad--mode-line-status)))
  (setq-local require-final-newline t)
  (setq-local filter-buffer-substring-function
              #'etherpad--filter-buffer-substring)
  (add-hook 'kill-buffer-hook #'etherpad-disconnect nil t))

(defun etherpad--mode-line-status ()
  "Return mode-line string with connection status and users."
  (concat " " (etherpad--connection-status-label)
          (when (etherpad--live-p)
            (concat " " (etherpad--user-count-label)))))


;;; Commands

(defun etherpad--user-line (id name &optional echo-style)
  "Format a user ID/NAME line.
If ECHO-STYLE is non-nil, return a compact line suitable for the minibuffer,
otherwise include author colours and a trailing newline."
  (let ((color (alist-get id etherpad--user-colors nil nil #'equal)))
    (if echo-style
        (format "%s%s (%s)%s"
                name
                (if (equal id etherpad--author-id) " (you)" "") id
                (if color (format " [%s]" color) ""))
      (propertize (format "  %s%s  (%s)\n" name
                          (if (equal id etherpad--author-id) " ← you" "") id)
                  'face (and color (list :foreground color))))))

(defun etherpad--users-content (users)
  "Return formatted buffer contents for USERS display."
  (let ((url (and etherpad--server-url etherpad--pad-id
                  (etherpad--pad-url etherpad--server-url etherpad--pad-id))))
    (format "Connected users on %s\n\n%s\nrev=%d  total: %d\n"
            (or url "?")
            (mapconcat (lambda (user)
                         (etherpad--user-line (car user) (cdr user)))
                       users "")
            (or etherpad--rev 0)
            (length users))))

(defun etherpad--display-users (&optional buffer)
  "Display connected users.
If BUFFER is true, show users in a buffer, otherwise use the minibuffer."
  (let ((users (and (etherpad--live-p)
                    (etherpad--all-users))))
    (cond ((not users)
           (message "No users connected"))
          (buffer
           (let ((content (etherpad--users-content users))
                 (ub (get-buffer-create "*etherpad-users*")))
             (with-current-buffer ub
               (let ((inhibit-read-only t))
                 (erase-buffer)
                 (insert content)
                 (goto-char (point-min)))
               (setq buffer-read-only t))
             (display-buffer ub)))
          (t
           (message "Connected users:\n%s"
                    (mapconcat (lambda (user)
                                 (etherpad--user-line (car user) (cdr user) t))
                               users "\n"))))))

;;;###autoload
(defun etherpad-who-here ()
  "Show currently connected users in the `*etherpad-users*' buffer."
  (interactive)
  (etherpad--display-users t))

(defun etherpad-list-users ()
  "List connected users in the minibuffer."
  (interactive)
  (etherpad--display-users))


;;; Sync and connection commands

(defun etherpad-check-sync ()
  "Report local sync state in the minibuffer."
  (interactive)
  (let ((ok t))
    (when (and etherpad--awaiting-ack
               (not (etherpad--live-p)))
      (message "etherpad: sync awaiting ack but WebSocket is closed")
      (etherpad--cancel-ack-timer)
      (etherpad--clear-inflight)
      (setq ok nil))
    (if ok
        (message "etherpad: sync OK  rev=%d  base-len=%d  users=%d  ack=%s"
                 (or etherpad--rev -1) (length (or etherpad--base-text ""))
                 (length (etherpad--all-users))
                 (if etherpad--awaiting-ack "waiting" "clear"))
      (message "etherpad: sync problems detected (see *Messages*)"))))

(defun etherpad-disconnect ()
  "Disconnect from the current Etherpad pad."
  (interactive)
  (setq etherpad--user-disconnected t)
  (etherpad--cancel-timers)
  (let ((ws etherpad--ws))
    (setq etherpad--ws nil)
    (etherpad--close-socket ws))
  (remove-hook 'after-change-functions #'etherpad--after-change t)
  (setq etherpad--connecting nil
        etherpad--author-id nil
        etherpad--rev nil
        etherpad--users nil
        etherpad--base-text nil
        etherpad--apool nil
        etherpad--author-attrib-num nil
        etherpad--reject-retry-count 0
        etherpad--resync-preserve nil
        etherpad--untagged-local-edits nil
        etherpad--reconnect-attempts 0
        etherpad--pending-attr-changes nil
        etherpad--inflight-attr-changes nil)
  (etherpad--clear-inflight)
  (etherpad--set-status-header-line)
  (message "etherpad: disconnected"))

;;;###autoload
(defun etherpad-reconnect ()
  "Reconnect to the current Etherpad pad."
  (interactive)
  (unless (and etherpad--server-url etherpad--pad-id)
    (user-error "No Etherpad pad to reconnect"))
  (etherpad--reconnect))

(defun etherpad--reconnect ()
  "Disconnect the current pad and reconnect with a short delay."
  (etherpad--clear-timer 'etherpad--stuck-reconnect-timer)
  (when (and etherpad--server-url
             etherpad--pad-id
             (buffer-live-p (current-buffer)))
    (let ((pad-url (etherpad--pad-url etherpad--server-url etherpad--pad-id))
          (name etherpad--author-name))
      (etherpad-disconnect)
      (setq etherpad--user-disconnected nil
            etherpad--resync-preserve t)
      (message "etherpad: reconnecting in 1s...")
      (etherpad--run-buffer-timer
       'etherpad--reconnect-timer 1.0
       (lambda ()
         (unless etherpad--user-disconnected
           (let ((etherpad-author-name name))
             (etherpad-connect pad-url))))))))


;;; Export

(defcustom etherpad-export-formats '("etherpad" "txt" "html" "pdf")
  "Export formats supported by the Etherpad API (can be extended with plugins)."
  :type '(repeat string) :group 'etherpad)

(defcustom etherpad-export-default-format "txt"
  "Default format for `etherpad-export'."
  :type 'string :group 'etherpad)

(defun etherpad--export-url (export-format)
  "Return the export URL for the current pad in EXPORT-FORMAT."
  (unless (and etherpad--server-url etherpad--pad-id)
    (user-error "No Etherpad pad to export"))
  (unless (member export-format etherpad-export-formats)
    (user-error "Unsupported export format: %s" export-format))
  (format "%s/export/%s"
          (etherpad--pad-url etherpad--server-url etherpad--pad-id)
          export-format))

(defun etherpad-export (filename &optional export-format)
  "Export current pad to FILENAME optionally in EXPORT-FORMAT.
Available formats depend on the server, customize `etherpad-export-formats'."
  (interactive
   (let* ((export-format (completing-read
                          "Export format: " etherpad-export-formats
                          nil t nil nil etherpad-export-default-format))
          (filename (read-file-name
                     (format "Export %s to: " export-format) nil
                     (expand-file-name
                      (concat (or etherpad--pad-id "etherpad")
                              "." export-format))
                     nil)))
     (list filename export-format)))
  (let ((export-format (or export-format
                           etherpad-export-default-format)))
    (condition-case err
        (url-copy-file (etherpad--export-url export-format) filename t)
      (error
       (user-error "Etherpad export failed: %s" (error-message-string err))))
    (message "etherpad: exported %s to %s"
             export-format (expand-file-name filename))))


;;; Author colours

(defun etherpad-toggle-author-colors ()
  "Toggle author-based text colouring in the Etherpad buffer."
  (interactive)
  (setq etherpad-author-colors (not etherpad-author-colors))
  (etherpad--refresh-faces)
  (etherpad--update-header-line)
  (message "etherpad: author colors %s"
           (if etherpad-author-colors "enabled" "disabled")))


(provide 'etherpad)
;;; etherpad.el ends here
