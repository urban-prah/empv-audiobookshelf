;;; empv-audiobookshelf-integration-tests.el --- mpv and HTTP integration tests -*- lexical-binding: t; -*-

;; Only synthetic data is used.  Audio is served on loopback by darkhttpd.
;; mpv uses a private socket, no configuration, and a null audio output.

(require 'ert)
(require 'cl-lib)
(require 'empv-audiobookshelf)

(defun empv-abs-integration--wait (predicate &optional timeout)
  "Wait at most TIMEOUT seconds for PREDICATE while servicing process events."
  (let ((deadline (+ (float-time) (or timeout 5))))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.02))
    (should (funcall predicate))))

(defmacro empv-abs-integration--with-player (&rest body)
  "Run BODY with real isolated mpv and HTTP audio, but a synthetic ABS API.
BODY can set `response' for GET requests.  PATCH payloads are collected in
`reports'.  Set `fail-progress' to simulate failed PATCH requests."
  (declare (indent 0))
  `(let* ((directory (make-temp-file "mpv-" t))
          (reservation (make-network-process :name "empv-abs-integration-port"
                                             :server t :host "127.0.0.1"
                                             :service t :noquery t))
          (port (process-contact reservation :service))
          (server nil)
          (empv-audiobookshelf-url (format "http://127.0.0.1:%d" port))
          (empv-audiobookshelf-api-key "SYNTHETIC-REVIEW-TOKEN")
          (empv-audiobookshelf-progress-sync-interval 3600)
          (empv-audiobookshelf--current nil)
          (empv-audiobookshelf--sync-timer nil)
          (empv-audiobookshelf--reports (make-hash-table :test #'equal))
          (empv-audiobookshelf--chapters-directory nil)
          (empv-socket-file (expand-file-name "mpv.sock" directory))
          (empv-mpv-args (list "--no-config" "--no-terminal" "--idle"
                              "--no-video" "--ao=null"
                              (concat "--input-ipc-server=" empv-socket-file)))
          (empv--process nil)
          (empv--network-process nil)
          (empv--ivjs-process nil)
          (empv--callback-table (make-hash-table :test 'equal))
          (empv--media-title-cache (make-hash-table :test 'equal))
          (empv--process-buffer "")
          (empv--filter-running nil)
          (empv-display-events nil)
          (reports nil)
          (fail-progress nil)
          (response '((id . "book-1")
                      (media . ((duration . 60)
                                (tracks . (((contentUrl . "/audio.wav"))))))
                      (userMediaProgress . ((currentTime . 12)
                                            (isFinished . :json-false))))))
     (delete-process reservation)
     (unwind-protect
         (progn
           (should (zerop (call-process
                           "ffmpeg" nil nil nil "-v" "error" "-f" "lavfi"
                           "-i" "anullsrc=r=8000:cl=mono" "-t" "60"
                           (expand-file-name "audio.wav" directory))))
           (setq server (make-process
                         :name "empv-abs-integration-http" :buffer nil :noquery t
                         :command (list "darkhttpd" directory "--addr" "127.0.0.1"
                                        "--port" (number-to-string port))))
           (empv-abs-integration--wait
            (lambda ()
              (condition-case nil
                  (let ((probe (make-network-process :name "empv-abs-integration-probe"
                                                     :host "127.0.0.1" :service port
                                                     :noquery t)))
                    (delete-process probe)
                    t)
                (file-error nil))))
           (cl-letf (((symbol-function 'empv-request)
                      (cl-function
                       (lambda (_url &key params headers data callback (method "GET"))
                         (ignore params headers data)
                         (should (equal method "GET"))
                         (if callback (funcall callback response) response))))
                     ((symbol-function 'url-retrieve)
                      (lambda (url callback &rest _)
                        (push (cons url (json-parse-string url-request-data :object-type 'alist)) reports)
                        (with-temp-buffer
                          (setq-local url-http-response-status (if fail-progress 500 204))
                          (funcall callback (when fail-progress '(:error (error http 500)))))
                        t)))
             (unwind-protect (progn ,@body)
               (empv-exit))))
       (when empv--process (empv-exit))
       (empv-audiobookshelf--stop-timer)
       (empv-audiobookshelf--cleanup-chapters)
       (when (process-live-p server) (delete-process server))
       (delete-directory directory t))))

(defconst empv-abs-integration--book
  '((type . audiobookshelf) (kind . book) (id . "book-1")
    (title . "Synthetic book") (duration . 60)))

(defun empv-abs-integration--playing-at (seconds)
  "Return non-nil once mpv is playing at or beyond SECONDS."
  (when (and empv-audiobookshelf--current (empv-running?))
    (let ((position (empv--send-command-sync '(get_property time-pos))))
      (and (numberp position) (>= position seconds)))))

(ert-deftest empv-abs-integration-single-file-default-http-backend ()
  (empv-abs-integration--with-player
    (empv-audiobookshelf-play empv-abs-integration--book)
    (empv-abs-integration--wait (lambda () (empv-abs-integration--playing-at 12)))))

(ert-deftest empv-abs-integration-multifile-resume-chapters-and-finish ()
  (empv-abs-integration--with-player
    (setq response
          '((id . "book-1")
            (media . ((duration . 120)
                      (tracks . (((contentUrl . "/audio.wav"))
                                 ((contentUrl . "/audio.wav"))))
                      (chapters . (((start . 0) (end . 60) (title . "One"))
                                   ((start . 60) (end . 120) (title . "Two"))))))
            (userMediaProgress . ((currentTime . 72) (isFinished . :json-false)))))
    (empv-audiobookshelf-play empv-abs-integration--book)
    (empv-abs-integration--wait (lambda () (empv-abs-integration--playing-at 72)))
    (should (= 120 (empv--send-command-sync '(get_property duration))))
    (should (equal '("One" "Two")
                   (mapcar (lambda (chapter) (alist-get 'title chapter))
                           (empv--send-command-sync '(get_property chapter-list)))))
    (empv-audiobookshelf-sync-progress)
    (empv-abs-integration--wait (lambda () reports))
    (should (>= (alist-get 'currentTime (cdar reports)) 72))
    (empv--send-command-sync '(seek 119.8 "absolute+exact"))
    (empv-abs-integration--wait
     (lambda () (seq-some (lambda (report) (eq t (alist-get 'isFinished (cdr report))))
                         reports)))
    (should (= 120 (alist-get 'currentTime (cdar reports))))))

(ert-deftest empv-abs-integration-exit-before-first-timer-saves-position ()
  (empv-abs-integration--with-player
    (empv-audiobookshelf-play empv-abs-integration--book)
    (empv-abs-integration--wait (lambda () (empv-abs-integration--playing-at 12)))
    (empv--send-command-sync '(seek 42 "absolute+exact"))
    (empv-abs-integration--wait (lambda () (empv-abs-integration--playing-at 42)))
    (empv-exit)
    (empv-abs-integration--wait (lambda () reports) 1)
    (should (>= (alist-get 'currentTime (cdar reports)) 42))))

(ert-deftest empv-abs-integration-switch-before-first-timer-saves-position ()
  (empv-abs-integration--with-player
    (empv-audiobookshelf-play empv-abs-integration--book)
    (empv-abs-integration--wait (lambda () (empv-abs-integration--playing-at 12)))
    (empv--send-command-sync '(seek 42 "absolute+exact"))
    (empv-abs-integration--wait (lambda () (empv-abs-integration--playing-at 42)))
    (empv-play (concat empv-audiobookshelf-url "/audio.wav"))
    (empv-abs-integration--wait (lambda () (null empv-audiobookshelf--current)))
    (empv-abs-integration--wait (lambda () reports) 1)
    (should (>= (alist-get 'currentTime (cdar reports)) 42))))

(ert-deftest empv-abs-integration-bookmarked-episode-refreshes-duration ()
  (empv-abs-integration--with-player
    (setq response
          '((id . "podcast-1")
            (media . ((episodes . (((id . "episode-1") (duration . 60)
                                    (audioTrack . ((contentUrl . "/audio.wav"))))))))
            (userMediaProgress . ((currentTime . 12) (isFinished . :json-false)))))
    ;; A bookmark made before download has zero duration.  The GET now has 60.
    (empv-audiobookshelf-play
     '((type . audiobookshelf) (kind . episode) (id . "episode-1")
       (itemId . "podcast-1") (title . "Synthetic episode") (duration . 0)))
    (empv-abs-integration--wait (lambda () (empv-abs-integration--playing-at 12)))
    (empv-audiobookshelf-sync-progress)
    (empv-abs-integration--wait (lambda () reports))
    (should (= 60 (alist-get 'duration (cdar reports))))))

(ert-deftest empv-abs-integration-paused-progress-retries-failed-update ()
  (empv-abs-integration--with-player
    (setq empv-audiobookshelf-progress-sync-interval 1
          fail-progress t)
    (empv-audiobookshelf-play empv-abs-integration--book)
    (empv-abs-integration--wait (lambda () (empv-abs-integration--playing-at 12)))
    (empv--send-command-sync '(set_property pause t))
    (empv-abs-integration--wait (lambda () reports))
    (let ((attempts (length reports)))
      (setq fail-progress nil)
      ;; The position is unchanged while paused, but the last PATCH failed.
      (empv-abs-integration--wait (lambda () (> (length reports) attempts)) 3))))

(ert-deftest empv-abs-integration-progress-http-retry ()
  ;; Use a real HTTP connection for the two outcomes the player tests stub.
  (let* ((requests nil)
         (clients nil)
         (empv-audiobookshelf--reports (make-hash-table :test #'equal))
         (server
          (make-network-process
           :name "empv-abs-progress-http" :server t :service t
           :host "127.0.0.1" :family 'ipv4 :noquery t :coding 'binary
           :log (lambda (_server client _message) (push client clients))
           :filter
           (lambda (process chunk)
             (let* ((request (concat (process-get process 'request) chunk))
                    (split (string-search "\r\n\r\n" request)))
               (process-put process 'request request)
               (when (and split (not (process-get process 'responded)))
                 (let* ((head (substring request 0 split))
                        (body (substring request (+ split 4)))
                        (case-fold-search t))
                   (when (and (string-match "content-length: *\\([0-9]+\\)" head)
                              (>= (length body) (string-to-number (match-string 1 head))))
                     (process-put process 'responded t)
                     (push (cons head (json-parse-string body :object-type 'alist)) requests)
                     (process-send-string
                      process
                      (concat (if (cdr requests)
                                  "HTTP/1.1 204 No Content"
                                "HTTP/1.1 500 Internal Server Error")
                              "\r\nContent-Length: 0\r\nConnection: close\r\n\r\n"))
                     (process-send-eof process)))))))))
    (unwind-protect
        (let* ((url-proxy-services nil)
               (empv-audiobookshelf-url
                (format "http://127.0.0.1:%s" (process-contact server :service)))
               (empv-audiobookshelf-api-key "SYNTHETIC-KEY")
               (empv-audiobookshelf--current nil)
               (empv-audiobookshelf--sync-timer nil))
          (unwind-protect
              (progn
                (empv-audiobookshelf--handle-path-change
                 (empv-uri-with-metadata "edl://example;"
                                         :audiobookshelf t :id "podcast-1"
                                         :episodeId "episode-1" :duration 60))
                (empv-audiobookshelf--handle-time-pos 23.5)
                (empv-audiobookshelf--handle-pause t)
                (empv-abs-integration--wait (lambda () (= (length requests) 2)))
                (dolist (request requests)
                  (should (string-prefix-p "PATCH /api/me/progress/podcast-1/episode-1 HTTP/" (car request)))
                  (should (string-match-p "\r\nAuthorization: Bearer SYNTHETIC-KEY\r\n" (car request)))
                  (should (equal (cdr request) '((currentTime . 23.5) (duration . 60)))))
                (empv-abs-integration--wait
                 (lambda () (zerop (hash-table-count empv-audiobookshelf--reports))))
                (empv-audiobookshelf--handle-pause t)
                (should (= (length requests) 2)))
            (empv-audiobookshelf--stop-timer)))
      (mapc #'delete-process clients)
      (delete-process server))))

(provide 'empv-audiobookshelf-integration-tests)
;;; empv-audiobookshelf-integration-tests.el ends here
