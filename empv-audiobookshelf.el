;;; empv-audiobookshelf.el --- Audiobookshelf support for empv -*- lexical-binding: t; -*-

;; Authors: Urban Prah, Isa Mert Gurbuz
;; Version: 0.1.0
;; Package-Requires: ((emacs "30.2") (empv "6.3.0"))
;; License: GPL-3.0-or-later

;; This file is free software: you can redistribute it and/or modify it
;; under the terms of the GNU General Public License as published by the
;; Free Software Foundation, either version 3 of the License, or (at your
;; option) any later version.  See LICENSE for details.

;;; Commentary:

;; Browse, search, and play Audiobookshelf media with empv and mpv.
;; See README.md for configuration and the required empv revision.

;;; Code:

(require 'empv)
(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'url-http)
(require 'url-util)

;; The v6.3.0 tag precedes the provider API commits.  Package.el checks
;; the version header but cannot express a dependency on a Git revision.
(eval-and-compile
  (unless (seq-every-p #'fboundp
                       '(empv-running? empv-cmd empv-request empv-remove-event
                         empv-uri-with-metadata empv-metadata-from-path
                         empv-register-bookmark-type))
    (error "empv-audiobookshelf needs empv from commit 1e64742 or newer; the v6.3.0 tag is too old")))

(defgroup empv-audiobookshelf nil
  "Browse and play media from Audiobookshelf."
  :group 'empv)

(defcustom empv-audiobookshelf-url nil
  "Audiobookshelf server URL, without a trailing slash.
For example: \"https://books.example.com\"."
  :group 'empv-audiobookshelf
  :type '(choice (const :tag "Not configured" nil) string))

(defcustom empv-audiobookshelf-api-key nil
  "Audiobookshelf API key or user access token.
Create one under Settings → API Keys in the Audiobookshelf web UI.  It
is sent as a Bearer token on API calls and as the `token' query
parameter on stream URLs handed to mpv."
  :group 'empv-audiobookshelf
  :type '(choice (const :tag "Not configured" nil) string))

(defcustom empv-audiobookshelf-result-count 50
  "Max number of results fetched per Audiobookshelf search or shelf request."
  :group 'empv-audiobookshelf
  :type 'integer)

(defcustom empv-audiobookshelf-progress-sync-interval 15
  "Seconds between listening-progress updates sent to Audiobookshelf.
Progress is also sent when playback is paused and when the playing item
changes or empv stops."
  :group 'empv-audiobookshelf
  :type 'integer)

(defvar empv-audiobookshelf--search-history nil)
(defvar empv-audiobookshelf--search-prompt "Audiobookshelf search: ")

;;;; Requests & builders

(defun empv-audiobookshelf--check-config ()
  "Signal a `user-error' unless Audiobookshelf is configured."
  (unless (seq-every-p (lambda (value)
                         (and (stringp value) (not (string-blank-p value))))
                       (list empv-audiobookshelf-url empv-audiobookshelf-api-key))
    (user-error "Please configure `empv-audiobookshelf-url' and `empv-audiobookshelf-api-key' first")))

(defun empv-audiobookshelf--headers (&optional json?)
  "Request headers for Audiobookshelf, with a JSON content type if JSON?."
  (cons (cons "Authorization" (concat "Bearer " empv-audiobookshelf-api-key))
        (when json? '(("Content-Type" . "application/json")))))

(defun empv-audiobookshelf--url (endpoint)
  "Build a URL for Audiobookshelf ENDPOINT, a path starting with a slash."
  (concat (string-remove-suffix "/" empv-audiobookshelf-url) endpoint))

(defun empv-audiobookshelf--wrap-callback (callback)
  "Wrap CALLBACK so it can safely open a minibuffer from a URL callback.
`url-retrieve' invokes callbacks with `inhibit-quit' bound and from a
process filter, so C-g in a `completing-read' would otherwise be
reported as an error."
  (lambda (result)
    (let ((inhibit-quit nil))
      (condition-case nil
          (funcall callback result)
        (quit nil)))))

(defun empv-audiobookshelf--request (endpoint &rest rest)
  "Make a GET request to Audiobookshelf ENDPOINT, like \"/api/libraries\".
REST are URL params as a plist; values are converted to strings and nil
values are dropped.  If the last of REST is a function, the request is
made asynchronously and that function is called with the parsed JSON
response.  Otherwise return the parsed response synchronously.
Request errors are handled by `empv-request'."
  (empv-audiobookshelf--check-config)
  (let* ((last-arg (car (last rest)))
         (callback (and (functionp last-arg) last-arg))
         (params (cl-loop for (key value) on (if callback (butlast rest) rest) by #'cddr
                          when value collect
                          (cons (intern (substring (symbol-name key) 1)) (format "%s" value)))))
    (empv-request (empv-audiobookshelf--url endpoint)
                  :headers (empv-audiobookshelf--headers)
                  :params params
                  :callback (when callback (empv-audiobookshelf--wrap-callback callback)))))

(defun empv-audiobookshelf--file-url (content-url)
  "Return a streamable URL for CONTENT-URL, an item file path from the API.
CONTENT-URL looks like \"/api/items/ID/file/INO\"; the API key is
appended as the `token' query parameter so that each entry works
stand-alone inside an `edl://' URI."
  (format "%s%stoken=%s"
          (empv-audiobookshelf--url content-url)
          (if (string-search "?" content-url) "&" "?")
          (url-hexify-string empv-audiobookshelf-api-key)))

(defun empv-audiobookshelf--edl (urls)
  "Return one mpv EDL URI that plays URLS back to back.
Use EDL even for one file so empv metadata never becomes part of an
HTTP URL.  mpv sees one continuous file whose timeline matches
the whole-book timeline Audiobookshelf uses for chapters and progress.
Each entry is length-prefixed (%N%) so URL characters need no escaping.
The `!no_chapters' header keeps mpv from making one chapter per segment
titled with the segment URL, which would expose the API token in the
chapter list."
  (concat "edl://!no_chapters;"
          (mapconcat (lambda (url) (format "%%%d%%%s" (string-bytes url) url)) urls ";")))

(defvar empv-audiobookshelf--chapters-directory nil
  "Private directory holding chapter files for this Emacs session.")

(defun empv-audiobookshelf--cleanup-chapters ()
  "Remove the temporary directory used for Audiobookshelf chapters."
  (when empv-audiobookshelf--chapters-directory
    (delete-directory empv-audiobookshelf--chapters-directory t)
    (setq empv-audiobookshelf--chapters-directory nil)))

(add-hook 'kill-emacs-hook #'empv-audiobookshelf--cleanup-chapters)

(defun empv-audiobookshelf--write-chapters-file (chapters id)
  "Write CHAPTERS of the item ID to an ffmetadata file and return its path.
CHAPTERS is a list of alists with `start', `end' (seconds) and `title',
as found in an item's `media.chapters'.  Return nil when CHAPTERS is
empty.  The file lives in a private temporary directory under a name
derived from ID, so playing an item again overwrites its own file
rather than leaving a new one behind.  It is handed to mpv through its
`chapters-file' option so that `empv-chapter-select' and friends see
the server-side chapters."
  (when chapters
    (unless empv-audiobookshelf--chapters-directory
      (setq empv-audiobookshelf--chapters-directory
            (make-temp-file "empv-audiobookshelf-" t)))
    (let ((file (expand-file-name (concat (secure-hash 'sha256 id) ".ffmeta")
                                  empv-audiobookshelf--chapters-directory))
          (coding-system-for-write 'utf-8))
      (with-temp-file file
        (insert ";FFMETADATA1\n")
        (dolist (chapter chapters)
          (let-alist chapter
            (insert (format "[CHAPTER]\nTIMEBASE=1/1000\nSTART=%d\nEND=%d\ntitle=%s\n"
                            (round (* 1000 .start))
                            (round (* 1000 .end))
                            (thread-last (or .title "")
                                         (replace-regexp-in-string "[\n\r]" " ")
                                         (replace-regexp-in-string "\\([=;#\\\\]\\)" "\\\\\\1")))))))
      file)))

;;;; Items

(defun empv-audiobookshelf--normalize-library (library)
  "Turn an Audiobookshelf LIBRARY object into an empv item."
  (let-alist library
    `((type . audiobookshelf)
      (kind . library)
      (id . ,.id)
      (title . ,.name)
      (mediaType . ,.mediaType))))

(defun empv-audiobookshelf--normalize-item (item)
  "Turn an Audiobookshelf library ITEM (minified or expanded) into an empv item.
Books become `book' items and podcasts `podcast' items."
  (let-alist item
    `((type . audiobookshelf)
      (kind . ,(if (equal .mediaType "podcast") 'podcast 'book))
      (id . ,.id)
      (libraryId . ,.libraryId)
      (title . ,.media.metadata.title)
      (author . ,(or .media.metadata.authorName .media.metadata.author))
      (duration . ,.media.duration)
      (count . ,(or .media.numTracks .media.numEpisodes)))))

(defun empv-audiobookshelf--normalize-episode (episode podcast)
  "Turn an Audiobookshelf podcast EPISODE into an empv `episode' item.
PODCAST is the normalized podcast item the episode belongs to, or nil
when EPISODE carries its own `podcast' object (as `recent-episodes'
results do)."
  (let-alist episode
    `((type . audiobookshelf)
      (kind . episode)
      (id . ,.id)
      (itemId . ,(or .libraryItemId (alist-get 'id podcast)))
      (title . ,.title)
      (author . ,(or (alist-get 'title podcast) .podcast.metadata.title .podcast.media.metadata.title))
      (duration . ,.duration)
      (publishedAt . ,.publishedAt)
      (contentUrl . ,.audioTrack.contentUrl))))

(defun empv-audiobookshelf--playable-p (item)
  "Non-nil unless ITEM is a book known to have no audio files.
Book libraries also hold ebook-only items; their minified form reports
zero tracks, and there is nothing mpv could play.  Items whose track
count is unknown (expanded items do not carry it) are kept."
  (not (and (eq (alist-get 'kind item) 'book)
            (eql (alist-get 'count item) 0))))

(defun empv-audiobookshelf--normalize-shelf-entity (entity)
  "Normalize ENTITY from a personalized shelf.
Podcast entities carry a `recentEpisode'; those become `episode' items,
everything else goes through `empv-audiobookshelf--normalize-item'."
  (let ((item (empv-audiobookshelf--normalize-item entity)))
    (if-let* ((episode (alist-get 'recentEpisode entity)))
        (empv-audiobookshelf--normalize-episode episode item)
      item)))

(defun empv-audiobookshelf--format-duration (seconds)
  "Format SECONDS as \"2h 05m\" or \"42m\"; \"?\" when SECONDS is nil."
  (if (not (numberp seconds))
      "?"
    (let* ((minutes (floor (/ seconds 60)))
           (hours (floor (/ minutes 60))))
      (if (> hours 0)
          (format "%dh %02dm" hours (% minutes 60))
        (format "%dm" minutes)))))

(defun empv-audiobookshelf--format-candidate (cand)
  "Format Audiobookshelf item CAND for `completing-read'."
  (propertize
   (let-alist cand
     (pcase .kind
       ('library (format "%s %s"
                         (propertize .title 'face 'bold)
                         (propertize (format "[%s]" .mediaType) 'face 'italic)))
       ('book (format "%s - %s %s"
                      (propertize (or .author "?") 'face 'italic)
                      (propertize (or .title "?") 'face 'bold)
                      (propertize (format "[%s]" (empv-audiobookshelf--format-duration .duration)) 'face 'italic)))
       ('podcast (format "%s %s"
                         (propertize (or .title "?") 'face 'bold)
                         (propertize (format "[%s episodes]" (or .count 0)) 'face 'italic)))
       ('episode (format "%s - %s %s%s"
                         (propertize (or .author "?") 'face 'italic)
                         (propertize (or .title "?") 'face 'bold)
                         (propertize (format "[%s]" (empv-audiobookshelf--format-duration .duration)) 'face 'italic)
                         (if .contentUrl "" (propertize " [not downloaded]" 'face 'italic))))
       (other (error "empv-audiobookshelf--format-candidate :: No formatter found for: %s" other))))
   'empv-item cand))

;;;; Playback

(defun empv-audiobookshelf--item-extract-url (obj urls)
  "Build the playable URI for Audiobookshelf item OBJ from its track URLS.
The item id, episode id and duration are attached as empv metadata (see
`empv-uri-with-metadata') so progress can be reported later."
  (let ((episode? (eq (alist-get 'kind obj) 'episode)))
    (empv-uri-with-metadata
     ;; Start a new EDL entry so mpv treats the ## metadata as a comment.
     (concat (empv-audiobookshelf--edl urls) ";")
     :title (replace-regexp-in-string
             "[\n\r]+\\|##" " "
             (or (alist-get 'title obj) "Audiobookshelf"))
     :kind (alist-get 'kind obj)
     :audiobookshelf t
     :id (if episode? (alist-get 'itemId obj) (alist-get 'id obj))
     :episodeId (when episode? (alist-get 'id obj))
     :duration (alist-get 'duration obj))))

(defun empv-audiobookshelf--progress-start (progress)
  "Resume position in seconds from a PROGRESS object.
Return 0 when PROGRESS is nil or the item is marked finished."
  (if (or (null progress) (eq (alist-get 'isFinished progress) t))
      0
    (or (alist-get 'currentTime progress) 0)))

(defun empv-audiobookshelf--resolve (obj callback)
  "Fetch what is needed to play Audiobookshelf item OBJ and call CALLBACK.
CALLBACK receives a playable plist: (:uri URI :start SECONDS
:chapters-file FILE-OR-NIL).  Books and episodes both need one item
request: books for their tracks and chapters, episodes for their audio
file and saved progress.  The episode's progress is requested with the
`episode' parameter, which unlike the per-item progress endpoint does
not 404 when nothing was listened to yet."
  (pcase (alist-get 'kind obj)
    ('book
     (empv-audiobookshelf--request
      (format "/api/items/%s" (alist-get 'id obj))
      :expanded 1 :include "progress"
      (lambda (item)
        (unless item
          (user-error "Audiobookshelf: could not fetch item %s" (alist-get 'id obj)))
        (let-alist item
          (let ((tracks (delq nil (mapcar (lambda (track) (alist-get 'contentUrl track))
                                          .media.tracks))))
            (unless tracks
              (user-error "Audiobookshelf: '%s' has no audio files" (alist-get 'title obj)))
            (funcall
             callback
             (list :uri (empv-audiobookshelf--item-extract-url
                         (cons (cons 'duration (or .media.duration (alist-get 'duration obj))) obj)
                         (mapcar #'empv-audiobookshelf--file-url tracks))
                   :start (empv-audiobookshelf--progress-start .userMediaProgress)
                   :chapters-file (empv-audiobookshelf--write-chapters-file
                                   .media.chapters (alist-get 'id obj)))))))))
    ('episode
     (empv-audiobookshelf--request
      (format "/api/items/%s" (alist-get 'itemId obj))
      :expanded 1 :include "progress" :episode (alist-get 'id obj)
      (lambda (item)
        (unless item
          (user-error "Audiobookshelf: could not fetch item %s" (alist-get 'itemId obj)))
        (let-alist item
          (let* ((episode (seq-find (lambda (ep) (equal (alist-get 'id ep) (alist-get 'id obj)))
                                    .media.episodes))
                 (content-url (let-alist episode .audioTrack.contentUrl))
                 (duration (alist-get 'duration episode)))
            (unless content-url
              (user-error "Audiobookshelf: episode '%s' is not downloaded on the server" (alist-get 'title obj)))
            (funcall
             callback
             (list :uri (empv-audiobookshelf--item-extract-url
                         (cons (cons 'duration duration) obj)
                         (list (empv-audiobookshelf--file-url content-url)))
                   :start (empv-audiobookshelf--progress-start .userMediaProgress)
                   :chapters-file nil)))))))
    (other (user-error "Not playable: %s" other))))

(defun empv-audiobookshelf--load-options (playable)
  "Per-file mpv options string for PLAYABLE: resume point and chapters."
  (string-join
   (delq nil
         (list (format "start=%s" (plist-get playable :start))
               (when-let* ((file (plist-get playable :chapters-file)))
                 (if (string-match-p "[,\"'%]" file)
                     (format "chapters-file=%%%d%%%s" (string-bytes file) file)
                   (format "chapters-file=%s" file)))))
   ","))

(defun empv-audiobookshelf--load (playable action)
  "Load PLAYABLE (see `empv-audiobookshelf--resolve') into mpv.
ACTION is one of `play', `enqueue' or `enqueue-next'.  Unlike
`empv-play', the file is loaded with mpv's per-file options so playback
resumes at the saved position and server chapters are attached."
  (let ((uri (plist-get playable :uri))
        (options (empv-audiobookshelf--load-options playable)))
    (pcase action
      ('play
       (empv-cmd-seq
        ('loadfile (list uri "append" -1 options))
        ('get_property 'playlist-count)
        ('playlist-play-index (1- it))
        ('set_property '(pause :json-false))))
      ('enqueue
       (empv-cmd 'loadfile (list uri "append-play" -1 options)))
      ('enqueue-next
       (empv-cmd 'loadfile (list uri "insert-next-play" -1 options))))
    (empv-display-event
     "%s %s"
     (if (eq action 'play) "Playing" "Enqueued")
     (plist-get (empv-metadata-from-path uri) :title))))

(defun empv-audiobookshelf--play-or-enqueue (playable)
  "Ask what to do with PLAYABLE and do it, like `empv-play-or-enqueue'."
  (empv-select-action _
    "Play" → (empv-audiobookshelf--load playable 'play)
    "Enqueue last" → (empv-audiobookshelf--load playable 'enqueue)
    "Enqueue next" → (empv-audiobookshelf--load playable 'enqueue-next)))

(defun empv-audiobookshelf--act (action obj)
  "Resolve Audiobookshelf item OBJ and load it with ACTION.
Only books and episodes are playable."
  (unless (memq (alist-get 'kind obj) '(book episode))
    (user-error "Not applicable for %s" (alist-get 'kind obj)))
  (empv-audiobookshelf--resolve obj (lambda (playable) (empv-audiobookshelf--load playable action))))

(defun empv-audiobookshelf-play (item)
  "Play the Audiobookshelf ITEM (a book or an episode), resuming where it was left."
  (empv-audiobookshelf--act 'play item))

(defun empv-audiobookshelf-enqueue (item)
  "Enqueue the Audiobookshelf ITEM at the end of the playlist."
  (empv-audiobookshelf--act 'enqueue item))

(defun empv-audiobookshelf-enqueue-next (item)
  "Enqueue the Audiobookshelf ITEM right after the current one."
  (empv-audiobookshelf--act 'enqueue-next item))

;;;; Progress

(cl-defstruct empv-audiobookshelf--playback
  path target duration position queued)

(defvar empv-audiobookshelf--current nil)
(defvar empv-audiobookshelf--sync-timer nil)

(cl-defstruct empv-audiobookshelf--report payload attempts)

(defvar empv-audiobookshelf--reports (make-hash-table :test #'equal)
  "Pending progress reports keyed by URL and request headers.")

(defun empv-audiobookshelf--report-progress (target payload)
  "Queue PAYLOAD for TARGET, keeping only the latest update for that item."
  (if-let* ((report (gethash target empv-audiobookshelf--reports)))
      (setf (empv-audiobookshelf--report-payload report) payload
            (empv-audiobookshelf--report-attempts report) 0)
    (let ((report (make-empv-audiobookshelf--report :payload payload :attempts 0)))
      (puthash target report empv-audiobookshelf--reports)
      (empv-audiobookshelf--send-report target report))))

(defun empv-audiobookshelf--send-report (target report)
  "Send REPORT to TARGET.  Keep at most one HTTP request per target in flight."
  (let* ((payload (empv-audiobookshelf--report-payload report))
         (url-request-method "PATCH")
         (url-request-data (encode-coding-string (json-serialize payload) 'utf-8))
         (url-request-extra-headers (cdr target))
         (url-max-redirections 0))
    (cl-incf (empv-audiobookshelf--report-attempts report))
    ;; empv-request only calls back on success.  Progress needs both results.
    (condition-case nil
        (url-retrieve
         (car target)
         (lambda (status)
           (let ((ok (and (not (plist-get status :error))
                          (bound-and-true-p url-http-response-status)
                          (<= 200 url-http-response-status 299))))
             (kill-buffer (current-buffer))
             (empv-audiobookshelf--report-result target report payload ok)))
         nil t t)
      (error (empv-audiobookshelf--report-result target report payload nil)))))

(defun empv-audiobookshelf--report-result (target report payload ok)
  "Handle OK for the sent PAYLOAD without discarding a newer REPORT."
  (cond
   ((not (eq payload (empv-audiobookshelf--report-payload report)))
    (empv-audiobookshelf--send-report target report))
   (ok (remhash target empv-audiobookshelf--reports))
   ((< (empv-audiobookshelf--report-attempts report) 4)
    (run-at-time (expt 2 (1- (empv-audiobookshelf--report-attempts report))) nil
                 #'empv-audiobookshelf--send-report target report))
   (t
    (remhash target empv-audiobookshelf--reports)
    (when (and empv-audiobookshelf--current
               (equal target (empv-audiobookshelf--playback-target
                              empv-audiobookshelf--current)))
      (setf (empv-audiobookshelf--playback-queued empv-audiobookshelf--current) nil))
    (message "Audiobookshelf: could not sync progress"))))

(defun empv-audiobookshelf--sync-now (&optional force finished)
  "Report the current position.  FORCE bypasses deduplication.
If FINISHED, report natural EOF instead of a regular position update."
  (when-let* ((state empv-audiobookshelf--current))
    (let* ((duration (empv-audiobookshelf--playback-duration state))
           (position (or (and finished duration)
                         (empv-audiobookshelf--playback-position state))))
      (when (or finished
                (and position
                     (or force (not (equal position
                                          (empv-audiobookshelf--playback-queued state))))))
        (setf (empv-audiobookshelf--playback-queued state) position)
        (empv-audiobookshelf--report-progress
         (empv-audiobookshelf--playback-target state)
         (delq nil (list (when position (cons 'currentTime (float position)))
                         (when duration (cons 'duration duration))
                         (when finished '(isFinished . t)))))))))

(defun empv-audiobookshelf--stop-timer ()
  "Cancel the periodic sync timer, if any."
  (when empv-audiobookshelf--sync-timer
    (cancel-timer empv-audiobookshelf--sync-timer)
    (setq empv-audiobookshelf--sync-timer nil)))

(defun empv-audiobookshelf--end-playback (&optional finished)
  "Send the last position and clear state.  FINISHED means natural EOF."
  (empv-audiobookshelf--sync-now nil finished)
  (setq empv-audiobookshelf--current nil)
  (empv-audiobookshelf--stop-timer))

(defun empv-audiobookshelf--handle-path-change (path)
  "Flush the outgoing entry and track the new PATH if it belongs to us."
  (unless (and empv-audiobookshelf--current
               (equal path (empv-audiobookshelf--playback-path
                            empv-audiobookshelf--current)))
    (empv-audiobookshelf--end-playback)
    (when-let* ((info (and (stringp path) (empv-metadata-from-path path)))
                ((plist-get info :audiobookshelf)))
      (let* ((id (url-hexify-string (plist-get info :id)))
             (episode (plist-get info :episodeId))
             (endpoint (concat "/api/me/progress/" id
                               (when episode (concat "/" (url-hexify-string episode)))))
             (duration (plist-get info :duration))
             (interval (max 1 empv-audiobookshelf-progress-sync-interval)))
        (setq empv-audiobookshelf--current
              (make-empv-audiobookshelf--playback
               :path path
               :target (cons (empv-audiobookshelf--url endpoint)
                             (empv-audiobookshelf--headers t))
               :duration (and (numberp duration) (> duration 0) duration)))
        (setq empv-audiobookshelf--sync-timer
              (run-with-timer interval interval #'empv-audiobookshelf--sync-now))))))

(defun empv-audiobookshelf--handle-time-pos (position)
  "Remember the latest POSITION independently of the HTTP sync timer."
  (when (and empv-audiobookshelf--current (numberp position))
    (setf (empv-audiobookshelf--playback-position empv-audiobookshelf--current)
          position)))

(defun empv-audiobookshelf--handle-end-file (event)
  "Flush progress for mpv's end-file EVENT.  Only natural EOF marks it finished."
  (empv-audiobookshelf--end-playback (equal (alist-get 'reason event) "eof")))

(defun empv-audiobookshelf--handle-pause (paused)
  "Sync progress when playback is PAUSED."
  (when (eq paused t)
    (empv-audiobookshelf--sync-now)))

;;;###autoload
(defun empv-audiobookshelf-sync-progress ()
  "Report the current playback position to Audiobookshelf now."
  (interactive)
  (unless (and empv-audiobookshelf--current (empv-running?))
    (user-error "Not playing an Audiobookshelf item"))
  (let ((state empv-audiobookshelf--current))
    (empv-cmd 'get_property 'time-pos
      (when (eq state empv-audiobookshelf--current)
        (empv-audiobookshelf--handle-time-pos it)
        (empv-audiobookshelf--sync-now t)))))

(defun empv-audiobookshelf--observe-player ()
  "Register Audiobookshelf progress listeners on the active mpv instance."
  (empv-event 'end-file #'empv-audiobookshelf--handle-end-file)
  (empv-observe 'path #'empv-audiobookshelf--handle-path-change)
  (empv-observe 'time-pos #'empv-audiobookshelf--handle-time-pos)
  (empv-observe 'pause #'empv-audiobookshelf--handle-pause))

(defun empv-audiobookshelf--handle-player-state (state)
  "Flush the last observed position if empv reports that it stopped."
  (when (and (eq state 'stopped) (not (empv-running?)))
    (empv-audiobookshelf--end-playback)))

(add-hook 'empv-init-hook #'empv-audiobookshelf--observe-player)
(add-hook 'empv-player-state-changed-hook #'empv-audiobookshelf--handle-player-state)
(when (empv-running?)
  (empv-audiobookshelf--observe-player))

;;;; Browsing

(defun empv-audiobookshelf--normalize-items-response (response)
  "Normalize a `/api/libraries/ID/items' RESPONSE into empv items.
Ebook-only books are dropped (see `empv-audiobookshelf--playable-p')."
  (seq-filter #'empv-audiobookshelf--playable-p
              (mapcar #'empv-audiobookshelf--normalize-item (alist-get 'results response))))

(defun empv-audiobookshelf--normalize-search-response (response)
  "Normalize a `/api/libraries/ID/search' RESPONSE into empv items.
Books and podcasts arrive under the `book' or `podcast' key, each
wrapped in a `libraryItem'.  Ebook-only books are dropped (see
`empv-audiobookshelf--playable-p')."
  (seq-filter #'empv-audiobookshelf--playable-p
              (mapcar (lambda (hit) (empv-audiobookshelf--normalize-item (alist-get 'libraryItem hit)))
                      (append (alist-get 'book response) (alist-get 'podcast response)))))

(defun empv-audiobookshelf--normalize-episodes (item podcast)
  "Normalize the episodes of expanded podcast ITEM, newest first.
PODCAST is the normalized podcast item."
  (let-alist item
    (thread-last .media.episodes
                 (mapcar (lambda (episode) (empv-audiobookshelf--normalize-episode episode podcast)))
                 (seq-sort-by (lambda (episode) (or (alist-get 'publishedAt episode) 0)) #'>))))

(defun empv-audiobookshelf--item-group (item)
  "Return the completion group for ITEM."
  (capitalize (symbol-name (alist-get 'kind item))))

(defun empv-audiobookshelf--result-handler (prompt &optional on-quit)
  "Return a handler that shows Audiobookshelf items with PROMPT.
The handler takes a list of normalized items.  ON-QUIT is called when
the selector is cancelled; nested selectors use it to go back to the
selector they were opened from."
  (lambda (items)
    (unless items
      (user-error "Audiobookshelf: nothing found"))
    (cl-labels
        ((show-results ()
                       (let ((selected
                              (condition-case nil
                                  (empv-completing-read-object
                                   prompt
                                   items
                                   :formatter #'empv-audiobookshelf--format-candidate
                                   :category 'empv-audiobookshelf-item
                                   :group #'empv-audiobookshelf--item-group
                                   :sort? nil)
                                (quit
                                 (if on-quit
                                     (progn (funcall on-quit) nil)
                                   (signal 'quit nil))))))
                         (when selected
                           (empv-audiobookshelf--act-on-candidate selected #'show-results)))))
      (show-results))))

(defun empv-audiobookshelf--act-on-candidate (selected &optional on-quit)
  "Act on SELECTED Audiobookshelf item.
Libraries and podcasts open a nested selector; books and episodes are
played or enqueued.  ON-QUIT is called when a nested selector is
cancelled."
  (let ((id (alist-get 'id selected))
        (title (alist-get 'title selected)))
    (pcase (alist-get 'kind selected)
      ('library
       (empv-audiobookshelf--request
        (format "/api/libraries/%s/items" id)
        :limit 0 :sort "media.metadata.title" :minified 1
        (lambda (response)
          (funcall (empv-audiobookshelf--result-handler (format "Select from '%s':" title) on-quit)
                   (empv-audiobookshelf--normalize-items-response response)))))
      ('podcast
       (empv-audiobookshelf--request
        (format "/api/items/%s" id)
        :expanded 1
        (lambda (item)
          (funcall (empv-audiobookshelf--result-handler (format "Select episode of '%s':" title) on-quit)
                   (empv-audiobookshelf--normalize-episodes item selected)))))
      ((or 'book 'episode)
       (empv-audiobookshelf--resolve selected #'empv-audiobookshelf--play-or-enqueue))
      (other (error "Not found %s" other)))))

(defun empv-audiobookshelf--select-library (callback &optional media-type)
  "Let the user pick a library and call CALLBACK with it.
MEDIA-TYPE, \"book\" or \"podcast\", restricts the choice.  When only
one library matches it is picked without asking."
  (empv-audiobookshelf--request
   "/api/libraries"
   (lambda (response)
     (let ((libraries
            (seq-filter (lambda (library)
                          (or (null media-type) (equal (alist-get 'mediaType library) media-type)))
                        (mapcar #'empv-audiobookshelf--normalize-library (alist-get 'libraries response)))))
       (pcase (length libraries)
         (0 (user-error "Audiobookshelf: no %slibraries found" (if media-type (concat media-type " ") "")))
         (1 (funcall callback (car libraries)))
         (_ (funcall callback
                     (empv-completing-read-object
                      "Select library:"
                      libraries
                      :formatter #'empv-audiobookshelf--format-candidate
                      :category 'empv-audiobookshelf-item
                      :sort? nil))))))))

(defun empv-audiobookshelf--search-library (library &optional initial)
  "Prompt for a query in LIBRARY, starting with INITIAL input if supplied."
  (let ((query (read-string empv-audiobookshelf--search-prompt initial
                            'empv-audiobookshelf--search-history)))
    (unless (string-blank-p query)
      (empv-audiobookshelf--request
       (format "/api/libraries/%s/search" (alist-get 'id library))
       :q query :limit empv-audiobookshelf-result-count
       (lambda (response)
         (funcall (empv-audiobookshelf--result-handler
                   "Search results:"
                   (lambda () (empv-audiobookshelf--search-library library query)))
                  (empv-audiobookshelf--normalize-search-response response)))))))

;;;; Interactive functions

;;;###autoload
(defun empv-audiobookshelf-browse ()
  "Browse an Audiobookshelf library: books, or podcasts and their episodes."
  (interactive)
  (empv-audiobookshelf--select-library #'empv-audiobookshelf--act-on-candidate))

;;;###autoload
(defun empv-audiobookshelf-search ()
  "Search books or podcasts in an Audiobookshelf library."
  (interactive)
  (empv-audiobookshelf--select-library #'empv-audiobookshelf--search-library))

;;;###autoload
(defun empv-audiobookshelf-continue-listening ()
  "Pick up an Audiobookshelf book or episode where you left off.
Shows the `Continue Listening' shelf of a library."
  (interactive)
  (empv-audiobookshelf--select-library
   (lambda (library)
     (empv-audiobookshelf--request
      (format "/api/libraries/%s/personalized" (alist-get 'id library))
      :limit empv-audiobookshelf-result-count
      (lambda (shelves)
        (let ((shelf (seq-find (lambda (shelf) (equal (alist-get 'id shelf) "continue-listening")) shelves)))
          (funcall (empv-audiobookshelf--result-handler "Continue listening:")
                   (seq-filter #'empv-audiobookshelf--playable-p
                               (mapcar #'empv-audiobookshelf--normalize-shelf-entity
                                       (alist-get 'entities shelf))))))))))

;;;###autoload
(defun empv-audiobookshelf-recent-episodes ()
  "List the newest unfinished podcast episodes of an Audiobookshelf library."
  (interactive)
  (empv-audiobookshelf--select-library
   (lambda (library)
     (empv-audiobookshelf--request
      (format "/api/libraries/%s/recent-episodes" (alist-get 'id library))
      :limit empv-audiobookshelf-result-count
      (lambda (response)
        (funcall (empv-audiobookshelf--result-handler "Recent episodes:")
                 (mapcar (lambda (episode) (empv-audiobookshelf--normalize-episode episode nil))
                         (alist-get 'episodes response))))))
   "podcast"))

(defun empv-audiobookshelf-bookmark-set (item)
  "Create an empv bookmark from Audiobookshelf ITEM."
  (empv-bookmark-set item))

;;;; Bookmarks

(defun empv-audiobookshelf--bookmark-record (target)
  "Return bookmark data for Audiobookshelf TARGET, an item or empv URI."
  (let* ((info (and (stringp target) (empv-metadata-from-path target)))
         (item (cond
                ((and (listp target) (eq (alist-get 'type target) 'audiobookshelf))
                 target)
                ((plist-get info :audiobookshelf)
                 (let ((id (plist-get info :id))
                       (episode-id (plist-get info :episodeId)))
                   `((kind . ,(if episode-id 'episode 'book))
                     (id . ,(or episode-id id))
                     (itemId . ,(and episode-id id))
                     (title . ,(plist-get info :title))
                     (duration . ,(plist-get info :duration))))))))
    (when item
      (cons (or (alist-get 'title item) "Audiobookshelf")
            (delq nil
                  (mapcar (lambda (key)
                            (let ((value (alist-get key item)))
                              (when value (cons key value))))
                          '(kind id itemId libraryId title author mediaType
                                 duration count publishedAt)))))))

(empv-register-bookmark-type
 'audiobookshelf
 :record #'empv-audiobookshelf--bookmark-record
 :jump #'empv-audiobookshelf--act-on-candidate)

;;;; Embark

(defvar embark-general-map)
(defvar embark-keymap-alist)
(defvar embark-transformer-alist)

(defun empv-audiobookshelf--embark-item-transformer (type target)
  "Extract the Audiobookshelf item object from TARGET, keeping its TYPE."
  (cons type (get-text-property 0 'empv-item target)))

(with-eval-after-load 'embark
  (defvar-keymap empv-audiobookshelf-item-action-map
    :doc "Action map for Audiobookshelf items, utilized by Embark."
    :parent embark-general-map
    "p" #'empv-audiobookshelf-play
    "e" #'empv-audiobookshelf-enqueue
    "n" #'empv-audiobookshelf-enqueue-next
    "b" #'empv-audiobookshelf-bookmark-set)

  (add-to-list 'embark-keymap-alist
               '(empv-audiobookshelf-item . empv-audiobookshelf-item-action-map))
  (setf (alist-get 'empv-audiobookshelf-item embark-transformer-alist)
        #'empv-audiobookshelf--embark-item-transformer))

(provide 'empv-audiobookshelf)
;;; empv-audiobookshelf.el ends here
