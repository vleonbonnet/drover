;;; drover-fake-opencode.el --- A fake OpenCode service for the remote layer's tests  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Valentin Leon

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

;; The OpenCode service of the agent (test/drover-remote-agent.el): an
;; HTTP server on 127.0.0.1, registered in a service.json of the agent's
;; directory as OpenCode's service registers itself, so that opencode.el
;; finds it as it finds the user's.  It serves sessions made on command,
;; their transcripts, an event stream, and runs a turn for each prompt
;; it is sent, echoing it, as the service would stream a reply: the
;; events first, the messages they name in the transcript before them.
;; It notes every request, so that the tests tell what reached it.  It
;; loads nothing of opencode.el, so that the bench copies it to another
;; host with the agent.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'url-util)

(defvar drover-fake-opencode--server nil
  "The listening process.")

(defvar drover-fake-opencode--password nil
  "The password requests must carry.")

(defvar drover-fake-opencode--streams nil
  "The connections of the event streams open.")

(defvar drover-fake-opencode--sessions (make-hash-table :test #'equal)
  "Session infos, by identifier.")

(defvar drover-fake-opencode--order nil
  "The identifiers of the sessions, in order made.")

(defvar drover-fake-opencode--messages (make-hash-table :test #'equal)
  "The messages of each session, oldest first, by its identifier.")

(defvar drover-fake-opencode--requests nil
  "The requests received, newest first, as (METHOD PATH BODY).")

(defvar drover-fake-opencode--serial 0
  "The number of the last identifier made.")

(defvar drover-fake-opencode-directory "C:/Users/agent/project"
  "The directory of the sessions, as another host spells it.")

(defvar drover-fake-opencode-moved-functions nil
  "Functions called with the identifier of a session once it moved.")

(defvar drover-fake-opencode-files
  '("C:/Users/agent/" "C:/Users/agent/project/" "C:/Users/agent/other/" "C:/Users/agent/notes.txt")
  "The files of the service's host that `/api/fs/list' lists, directories ending in a slash.
A session moves only to one of these directories.")

(defun drover-fake-opencode--id (prefix)
  "Return a new identifier of PREFIX, increasing as the service's do."
  (format "%s_%014d%012d" prefix (truncate (* 1000 (float-time))) (cl-incf drover-fake-opencode--serial)))

(defun drover-fake-opencode--now ()
  "Return the time now, in milliseconds."
  (truncate (* 1000 (float-time))))

;;;; HTTP

(defconst drover-fake-opencode--piece 16384
  "Bytes written at most at once on a connection, the rest from timers.
Emacs on Windows does not read while it writes to a socket: this Emacs
reading what it writes itself, as the agent's own opencode.el does,
would wait for itself forever on a large answer.")

(defun drover-fake-opencode--write (connection bytes)
  "Write BYTES on CONNECTION, a piece at a time, after what waits to be written."
  (let ((queue (process-get connection 'fake-queue)))
    (process-put connection 'fake-queue (append queue (list bytes)))
    (unless queue
      (drover-fake-opencode--write-next connection))))

(defun drover-fake-opencode--write-next (connection)
  "Write the next piece queued for CONNECTION."
  (when-let* ((queue (process-get connection 'fake-queue)))
    (if (not (process-live-p connection))
        (process-put connection 'fake-queue nil)
      (let ((bytes (car queue)))
        (process-send-string connection (substring bytes 0 (min drover-fake-opencode--piece (length bytes))))
        (if (> (length bytes) drover-fake-opencode--piece)
            (setcar queue (substring bytes drover-fake-opencode--piece))
          (process-put connection 'fake-queue (cdr queue)))
        (when (process-get connection 'fake-queue)
          (run-at-time 0 nil #'drover-fake-opencode--write-next connection))))))

(defun drover-fake-opencode--respond (connection status value)
  "Answer CONNECTION with STATUS and VALUE as JSON, keeping it open."
  (when (process-live-p connection)
    (let ((payload (encode-coding-string (if (stringp value) value (json-serialize value)) 'utf-8)))
      (drover-fake-opencode--write
       connection
       (concat (format "HTTP/1.1 %d %s\r\n" status (if (< status 400) "OK" "Error"))
               "Content-Type: application/json\r\n"
               (format "Content-Length: %d\r\n" (length payload))
               "Connection: keep-alive\r\nKeep-Alive: timeout=5\r\n\r\n"
               payload)))))

(defun drover-fake-opencode--send (event)
  "Send EVENT, an alist, on every event stream as one frame."
  (let ((frame (encode-coding-string (concat "data: " (json-serialize event) "\n\n") 'utf-8)))
    (setq drover-fake-opencode--streams (seq-filter #'process-live-p drover-fake-opencode--streams))
    (dolist (stream drover-fake-opencode--streams)
      (drover-fake-opencode--write stream frame))))

(defun drover-fake-opencode--event (type data &optional id)
  "Send an event of TYPE with DATA, identified by ID or a new identifier; return it."
  (let ((id (or id (drover-fake-opencode--id "evt"))))
    (drover-fake-opencode--send `((id . ,id) (created . ,(drover-fake-opencode--now)) (type . ,type)
                                  (location (directory . ,drover-fake-opencode-directory))
                                  (data . ,data)))
    id))

(defun drover-fake-opencode--query (path)
  "Return the query of PATH as an alist of strings."
  (when-let* ((start (string-search "?" path)))
    (mapcar (lambda (pair)
              (let ((parts (split-string pair "=")))
                (cons (url-unhex-string (car parts)) (url-unhex-string (or (cadr parts) "")))))
            (split-string (substring path (1+ start)) "&" t))))

(defun drover-fake-opencode--messages-page (id query)
  "Return the page of session ID's messages QUERY asks for."
  (let* ((messages (gethash id drover-fake-opencode--messages))
         (messages (if (equal (cdr (assoc "order" query)) "desc") (reverse messages) messages))
         (limit (and (assoc "limit" query) (string-to-number (cdr (assoc "limit" query)))))
         (type (cdr (assoc "type" query)))
         (messages (if type (seq-filter (lambda (m) (equal (alist-get 'type m) type)) messages) messages)))
    `((data . ,(vconcat (if limit (seq-take messages limit) messages)))
      (cursor . ,(make-hash-table)))))

(defun drover-fake-opencode--directory (name)
  "Return NAME, a directory of the service's host, ending in a slash."
  (if (string-suffix-p "/" name) name (concat name "/")))

(defun drover-fake-opencode--relative (file location)
  "Return FILE relative to LOCATION, both of the service's host, as the service tells entries.
As a service on Windows does: with backslashes, LOCATION itself \".\",
a directory's name ending in a backslash."
  (let ((from (split-string location "/" t))
        (to (split-string file "/" t)))
    (while (and from to (equal (car from) (car to)))
      (setq from (cdr from) to (cdr to)))
    (concat (string-join (or (append (make-list (length from) "..") to) '(".")) "\\")
            (if (string-suffix-p "/" file) "\\" ""))))

(defun drover-fake-opencode--list (connection query headers)
  "Answer on CONNECTION the files in the directory QUERY's path names, as `/api/fs/list'.
The location is the one HEADERS name, else the sessions' directory."
  (let* ((location (drover-fake-opencode--directory
                    (if-let* ((named (alist-get "x-opencode-directory" headers nil nil #'equal)))
                        (url-unhex-string named)
                      drover-fake-opencode-directory)))
         (path (alist-get "path" query nil nil #'equal))
         (parent (drover-fake-opencode--directory
                  (cond ((null path) location)
                        ((string-match-p "\\`\\(?:/\\|[A-Za-z]:/\\)" path) path)
                        (t (concat location path))))))
    (if (not (member parent drover-fake-opencode-files))
        (drover-fake-opencode--respond connection 404 `((_tag . "FileNotFoundError")
                                                        (message . ,(format "Directory not found: %s" parent))))
      (drover-fake-opencode--respond
       connection 200
       ;; Its host's name: `directory-file-name' would lowercase a drive on Windows.
       `((location (directory . ,(string-remove-suffix "/" location)))
         (data . ,(vconcat
                   (seq-keep (lambda (file)
                               (when (and (string-prefix-p parent file) (not (equal parent file))
                                          (not (string-search "/" (string-remove-suffix "/" (substring file (length parent))))))
                                 `((path . ,(drover-fake-opencode--relative file location))
                                   (type . ,(if (string-suffix-p "/" file) "directory" "file")))))
                             drover-fake-opencode-files))))))))

(defun drover-fake-opencode--move (connection id body)
  "Move session ID to the directory BODY names, answering on CONNECTION.
The move is told as the service tells it, by a message of the transcript
and the event naming it."
  (let* ((sent (condition-case nil (json-parse-string body :object-type 'alist) (error nil)))
         (directory (alist-get 'directory sent)))
    (if (not (and (stringp directory)
                  (member (drover-fake-opencode--directory directory) drover-fake-opencode-files)))
        (drover-fake-opencode--respond connection 400 `((_tag . "InvalidRequestError")
                                                        (message . ,(format "Not a directory: %s" directory))))
      (let ((info (gethash id drover-fake-opencode--sessions))
            (event (drover-fake-opencode--id "evt")))
        (setf (alist-get 'location info) `((directory . ,directory)))
        (puthash id info drover-fake-opencode--sessions)
        (puthash id (append (gethash id drover-fake-opencode--messages)
                            (list `((id . ,(concat "msg_" (string-remove-prefix "evt_" event)))
                                    (time (created . ,(drover-fake-opencode--now)))
                                    (type . "location-switched") (location (directory . ,directory)))))
                 drover-fake-opencode--messages)
        (drover-fake-opencode--respond connection 200 `((data . ,info)))
        (drover-fake-opencode--event "session.moved" `((sessionID . ,id) (projectID . "project_moved")
                                                       (location (directory . ,directory)))
                                     event)
        (run-hook-with-args 'drover-fake-opencode-moved-functions id)))))

(defun drover-fake-opencode--handle (connection method path headers body)
  "Answer METHOD on PATH with HEADERS and BODY, from CONNECTION."
  (push (list method path body) drover-fake-opencode--requests)
  (let* ((bare (car (split-string path "?")))
         (query (drover-fake-opencode--query path))
         (auth (cdr (assoc "authorization" headers))))
    (cond
     ((not (equal auth (concat "Basic " (base64-encode-string
                                         (concat "opencode:" drover-fake-opencode--password) t))))
      (drover-fake-opencode--respond connection 401 '((message . "Unauthorized"))))
     ((equal bare "/api/info")
      (drover-fake-opencode--respond connection 200 `((pid . ,(emacs-pid)) (version . "2.0.0-fake"))))
     ((equal bare "/api/event")
      (drover-fake-opencode--write connection (concat "HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\n"
                                                      "Cache-Control: no-cache\r\n\r\n"))
      (push connection drover-fake-opencode--streams)
      (drover-fake-opencode--write connection (concat "data: " (json-serialize '((type . "server.connected")
                                                                                 (data . :null)))
                                                      "\n\n")))
     ((equal bare "/api/session")
      (drover-fake-opencode--respond connection 200
                                     `((data . ,(vconcat (delq nil (mapcar (lambda (id) (gethash id drover-fake-opencode--sessions))
                                                                           drover-fake-opencode--order))))
                                       (cursor . ,(make-hash-table)))))
     ((equal bare "/api/session/active")
      (drover-fake-opencode--respond connection 200 `((data . ,(make-hash-table)))))
     ((member bare '("/api/agent"))
      (drover-fake-opencode--respond connection 200 '((data . [((id . "build") (mode . "primary"))]))))
     ((member bare '("/api/model" "/api/provider" "/api/command"))
      (drover-fake-opencode--respond connection 200 '((data . []))))
     ((equal bare "/api/fs/list")
      (drover-fake-opencode--list connection query headers))
     ((string-match "\\`/api/experimental/session/\\([^/]+\\)/export\\'" bare)
      (let* ((id (match-string 1 bare))
             (info (gethash id drover-fake-opencode--sessions)))
        (if info
            (drover-fake-opencode--respond
             connection 200 `((data (info . ,info)
                                    (messages . ,(vconcat (gethash id drover-fake-opencode--messages))))))
          (drover-fake-opencode--respond connection 404 `((_tag . "SessionNotFoundError")
                                                          (message . ,(format "Session not found: %s" id)))))))
     ((and (equal bare "/api/experimental/session/import") (equal method "POST"))
      (let* ((sent (condition-case nil
                       (json-parse-string body :object-type 'alist :null-object nil :false-object :false)
                     (error nil)))
             (info (alist-get 'info sent))
             (id (alist-get 'id info))
             (directory (alist-get 'directory (alist-get 'location sent))))
        (cond
         ((not (and (stringp id) (stringp directory) (assq 'messages sent)))
          (drover-fake-opencode--respond connection 400 '((_tag . "InvalidRequestError") (message . "Invalid"))))
         ((gethash id drover-fake-opencode--sessions)
          (drover-fake-opencode--respond connection 409 `((_tag . "ConflictError")
                                                          (message . ,(format "Session already exists: %s" id)))))
         (t
          (setf (alist-get 'location info) `((directory . ,directory)))
          (setq drover-fake-opencode--order (append drover-fake-opencode--order (list id)))
          (puthash id info drover-fake-opencode--sessions)
          (puthash id (append (alist-get 'messages sent) nil) drover-fake-opencode--messages)
          (drover-fake-opencode--event "session.created" `((sessionID . ,id)))
          (drover-fake-opencode--respond connection 200 `((data . ,info)))))))
     ((string-match "\\`/api/session/\\([^/]+\\)\\(/.*\\)?\\'" bare)
      (let* ((id (match-string 1 bare))
             (rest (or (match-string 2 bare) ""))
             (info (gethash id drover-fake-opencode--sessions)))
        (cond
         ((not info)
          (drover-fake-opencode--respond connection 404 `((_tag . "NotFoundError")
                                                          (message . ,(format "Session not found: %s" id)))))
         ((and (equal rest "") (equal method "GET"))
          (drover-fake-opencode--respond connection 200 `((data . ,info))))
         ((and (equal rest "") (equal method "DELETE"))
          (remhash id drover-fake-opencode--sessions)
          (drover-fake-opencode--respond connection 200 '((data . t))))
         ((equal rest "/message")
          (drover-fake-opencode--respond connection 200 (drover-fake-opencode--messages-page id query)))
         ((string-prefix-p "/message/" rest)
          (let ((wanted (substring rest 9)))
            (if (seq-find (lambda (m) (equal (alist-get 'id m) wanted)) (gethash id drover-fake-opencode--messages))
                (drover-fake-opencode--respond connection 200 '((data . t)))
              (drover-fake-opencode--respond connection 404 '((message . "Message not found"))))))
         ((member rest '("/inbox" "/permission"))
          (drover-fake-opencode--respond connection 200 '((data . []))))
         ((equal rest "/form")
          (drover-fake-opencode--respond connection 200 `((data . ,(vconcat (gethash id drover-fake-opencode--forms))))))
         ((string-match "\\`/form/\\([^/]+\\)\\(/reply\\)?\\'" rest)
          (drover-fake-opencode--settle-form connection id (match-string 1 rest)
                                             (and (match-string 2 rest) (equal method "POST"))
                                             (equal method "DELETE")))
         ((equal rest "/view")
          (drover-fake-opencode--respond connection 200 '((data . t))))
         ((and (equal rest "/move") (equal method "POST"))
          (drover-fake-opencode--move connection id body))
         ((and (equal rest "/prompt") (equal method "POST"))
          (let* ((sent (condition-case nil (json-parse-string body :object-type 'alist) (error nil)))
                 (item `((id . ,(or (alist-get 'id sent) (drover-fake-opencode--id "msg")))
                         (sessionID . ,id) (type . "user")
                         (payload (text . ,(or (alist-get 'text sent) "")))
                         (delivery . "steer"))))
            (drover-fake-opencode--respond connection 200 `((data . ,item)))
            (run-at-time 0.02 nil #'drover-fake-opencode-turn id (alist-get 'text sent) (alist-get 'id item))))
         (t (drover-fake-opencode--respond connection 404 '((message . "Not found")))))))
     (t (drover-fake-opencode--respond connection 404 '((message . "Not found")))))))

(defun drover-fake-opencode--filter (connection output)
  "Collect OUTPUT of CONNECTION and answer each request once complete."
  (let ((input (concat (or (process-get connection 'input) "") output))
        (done nil))
    (while (not done)
      (setq done t)
      (when-let* ((end (string-search "\r\n\r\n" input)))
        (let* ((lines (split-string (substring input 0 end) "\r\n"))
               (start (split-string (car lines) " "))
               (headers (delq nil (mapcar (lambda (line)
                                            (when (string-match "\\`\\([^:]+\\): *\\(.*\\)\\'" line)
                                              (cons (downcase (match-string 1 line)) (match-string 2 line))))
                                          (cdr lines))))
               (length (string-to-number (or (cdr (assoc "content-length" headers)) "0")))
               (body-start (+ end 4)))
          (when (>= (- (length input) body-start) length)
            (let ((body (decode-coding-string (substring input body-start (+ body-start length)) 'utf-8)))
              (setq input (substring input (+ body-start length))
                    done nil)
              (process-put connection 'input input)
              (drover-fake-opencode--handle connection (car start) (cadr start) headers body))))))
    (process-put connection 'input input)))

;;;; Sessions and turns

(defvar drover-fake-opencode--forms (make-hash-table :test #'equal)
  "The forms each session asks, oldest first, by its identifier.")

(defun drover-fake-opencode-ask (id form)
  "Have session ID ask the question tool's form FORM: a question and a multiselect.
The first has a body and options with descriptions; both take an
answer of one's own."
  (let ((asked `((id . ,form) (sessionID . ,id) (title . "Questions") (metadata (kind . "question"))
                 (fields . [((key . "q0") (type . "string") (title . "Way")
                             (description . "Which way should the fix go?")
                             (body . "The fix can go **left**, which is cheap.") (custom . t)
                             (options . [((value . "Left") (label . "Left") (description . "Cheap and quick"))
                                         ((value . "Right") (label . "Right") (description . "Safer"))]))
                            ((key . "q1") (type . "multiselect") (title . "Checks")
                             (description . "Which checks should run?") (custom . t)
                             (options . [((value . "Unit") (label . "Unit")) ((value . "Lint") (label . "Lint"))]))]))))
    (puthash id (append (gethash id drover-fake-opencode--forms) (list asked)) drover-fake-opencode--forms)
    (drover-fake-opencode--event "form.created" `((form . ,asked)))))

(defun drover-fake-opencode--settle-form (connection id form reply dismiss)
  "Settle FORM of session ID as CONNECTION asks: REPLY answers it, DISMISS cancels it."
  (let ((asked (seq-find (lambda (other) (equal (alist-get 'id other) form))
                         (gethash id drover-fake-opencode--forms))))
    (if (not (and asked (or reply dismiss)))
        (drover-fake-opencode--respond connection 404 '((message . "Form not found")))
      (puthash id (delq asked (gethash id drover-fake-opencode--forms)) drover-fake-opencode--forms)
      (drover-fake-opencode--respond connection 200 '((data . t)))
      (drover-fake-opencode--event (if reply "form.replied" "form.cancelled")
                                   `((id . ,form) (sessionID . ,id))))))

(defun drover-fake-opencode-add (id title &optional directory)
  "Make the session ID, of TITLE, idle, with a turn already.
It runs in DIRECTORY, by default `drover-fake-opencode-directory'."
  (let ((now (drover-fake-opencode--now)))
    (unless (gethash id drover-fake-opencode--sessions)
      (setq drover-fake-opencode--order (append drover-fake-opencode--order (list id))))
    (puthash id `((id . ,id) (title . ,title) (agent . "build")
                  (location (directory . ,(or directory drover-fake-opencode-directory)))
                  (time (created . ,now) (updated . ,now)))
             drover-fake-opencode--sessions)
    (puthash id (list `((id . ,(drover-fake-opencode--id "msg")) (time (created . ,now))
                        (type . "user") (text . ,(concat "First prompt of " title)))
                      `((id . ,(drover-fake-opencode--id "msg")) (time (created . ,now) (completed . ,now))
                        (type . "assistant") (agent . "build")
                        (content . [((type . "text") (text . ,(concat "First reply of " title)))])))
             drover-fake-opencode--messages)))

(defun drover-fake-opencode-turn (id text &optional inbox)
  "Run a turn of session ID for the prompt TEXT, its inbox item INBOX if sent.
The reply echoes TEXT; each message goes in the transcript before the
event naming it, as the service appends them."
  (when (gethash id drover-fake-opencode--sessions)
    (let ((inbox (or inbox (drover-fake-opencode--id "msg")))
          (reply (drover-fake-opencode--id "msg"))
          (answer (concat "Echo: " text))
          (now (drover-fake-opencode--now))
          (session `((sessionID . ,id))))
      (cl-flet ((add (message)
                  (puthash id (append (gethash id drover-fake-opencode--messages) (list message))
                           drover-fake-opencode--messages)))
        (drover-fake-opencode--event "session.inbox.enqueued"
                                     `((sessionID . ,id) (inboxID . ,inbox)
                                       (item (type . "user") (payload (text . ,text)) (delivery . "steer"))))
        (drover-fake-opencode--event "session.execution.started" session)
        (add `((id . ,inbox) (time (created . ,now)) (type . "user") (text . ,text)))
        (drover-fake-opencode--event "session.inbox.delivered" `((sessionID . ,id) (inboxID . ,inbox)))
        (add `((id . ,reply) (time (created . ,now) (completed . ,now)) (type . "assistant") (agent . "build")
               (content . [((type . "text") (text . ,answer))])))
        (drover-fake-opencode--event "session.step.started"
                                     `((sessionID . ,id) (agent . "build") (assistantMessageID . ,reply)
                                       (started . ,now)))
        (drover-fake-opencode--event "session.text.started"
                                     `((sessionID . ,id) (assistantMessageID . ,reply) (ordinal . 0)))
        (drover-fake-opencode--event "session.text.delta"
                                     `((sessionID . ,id) (assistantMessageID . ,reply) (ordinal . 0)
                                       (delta . ,answer)))
        (drover-fake-opencode--event "session.text.ended"
                                     `((sessionID . ,id) (assistantMessageID . ,reply) (ordinal . 0)
                                       (text . ,answer)))
        (drover-fake-opencode--event "session.step.ended"
                                     `((sessionID . ,id) (assistantMessageID . ,reply) (finish . "stop")
                                       (tokens (input . 10) (output . 5) (reasoning . 0)
                                               (cache (read . 0) (write . 0)))))
        (let ((idle (drover-fake-opencode--id "evt")))
          (add `((id . ,(concat "msg_" (substring idle 4))) (time (created . ,now)) (type . "idle")
                 (outcome . "succeeded")))
          (drover-fake-opencode--send `((id . ,idle) (created . ,now) (type . "session.execution.succeeded")
                                        (data . ,session))))))))

(defun drover-fake-opencode-archive (id)
  "Archive the session ID, as a client would, telling its event."
  (when-let* ((info (gethash id drover-fake-opencode--sessions)))
    (let ((now (drover-fake-opencode--now)))
      (setf (alist-get 'archived (alist-get 'time info)) now)
      (drover-fake-opencode--event "session.archived" `((sessionID . ,id))))))

(defun drover-fake-opencode-requests (&optional method)
  "Return the requests received, oldest first, of METHOD if given, as (METHOD PATH BODY)."
  (seq-filter (lambda (request) (or (null method) (equal (car request) method)))
              (reverse drover-fake-opencode--requests)))

(defun drover-fake-opencode-start (directory)
  "Start the service, registered in DIRECTORY's service.json; return that file."
  (setq drover-fake-opencode--password (format "fake-%d" (random 1000000))
        drover-fake-opencode--server
        (make-network-process :name "fake-opencode" :server t :host "127.0.0.1" :service t
                              :family 'ipv4 :noquery t :coding 'binary
                              :filter #'drover-fake-opencode--filter
                              :sentinel #'ignore))
  ;; The connections it accepts inherit the mark, for the stop.
  (process-put drover-fake-opencode--server 'drover-fake-opencode t)
  (let ((file (expand-file-name "service.json" directory)))
    (with-temp-file file
      (insert (json-serialize `((id . "svc_fake") (version . "2.0.0-fake")
                                (url . ,(format "http://127.0.0.1:%d"
                                                (process-contact drover-fake-opencode--server :service)))
                                (pid . ,(emacs-pid))
                                (password . ,drover-fake-opencode--password)))))
    file))

(defun drover-fake-opencode-stop ()
  "Stop the service, its connections too, which outlive the listening process."
  (dolist (process (process-list))
    (when (process-get process 'drover-fake-opencode)
      (delete-process process)))
  (setq drover-fake-opencode--server nil
        drover-fake-opencode--streams nil))

(defun drover-fake-opencode-port ()
  "Return the port the service listens on."
  (process-contact drover-fake-opencode--server :service))

(provide 'drover-fake-opencode)
;;; drover-fake-opencode.el ends here
