;;; command-context-test.el --- Global vs local command behaviour  -*- lexical-binding: t; -*-

(require 'ert)
(require 'ert-x)
(require 'cl-lib)
(require 'advent-mode)
(require 'warnings)

(defmacro advent-test--outside-day (&rest body)
  "Run BODY with `advent-root-dir' set and the context outside any day dir."
  (declare (indent 0))
  `(let* ((root (make-temp-file "aoc-root-" t))
          (advent-root-dir root)
          (elsewhere (make-temp-file "aoc-elsewhere-" t))
          (default-directory (file-name-as-directory elsewhere))
          (buffer-file-name nil))
     ,@body))

(ert-deftest advent-commands-reject-partial-year-day ()
  "A partial pair fails before a command looks up or acts on a puzzle."
  (ert-with-temp-directory advent-root-dir
    (make-directory (expand-file-name "year2023/day05" advent-root-dir) t)
    (let ((unexpected (lambda (&rest _) (ert-fail "Used a fallback or opened a puzzle"))))
      (cl-letf (((symbol-function 'advent--context-year-day) unexpected)
                ((symbol-function 'advent--existing-days) unexpected)
                ((symbol-function 'advent--prompt-year-day) unexpected)
                ((symbol-function 'advent--puzzle-on-date) unexpected)
                ((symbol-function 'advent--ensure-cookie-or-error) unexpected)
                ((symbol-function 'dired) unexpected))
        (dolist (call '((advent-open-day) (advent-create-day) (advent-today)
                        (advent-browse-problem-page) (advent-fetch-input)
                        (advent-submit-answer "42" 1)))
          (dolist (pair '((2024 nil) (nil 5)))
            (ert-info ((format "Calling %S with %S" call pair))
              (let ((err (should-error (apply (car call) (append (cdr call) pair))
                                       :type 'user-error)))
                (should (equal (error-message-string err)
                               "Supply both YEAR and DAY"))))))))))

(ert-deftest advent-commands-reject-locked-puzzle-before-side-effects ()
  (ert-with-temp-directory advent-root-dir
    (let ((time (encode-time 59 59 4 1 12 2026 t))
          (advent-timezone "Asia/Tokyo")
          (unexpected (lambda (&rest _) (ert-fail "Acted on a locked puzzle"))))
      (cl-letf (((symbol-function 'current-time) (lambda () time))
                ((symbol-function 'advent--ensure-cookie-or-error) unexpected)
                ((symbol-function 'url-retrieve-synchronously) unexpected)
                ((symbol-function 'eww-browse-url) unexpected)
                ((symbol-function 'dired) unexpected))
        (dolist (call '((advent-fetch-input 2026 1) (advent-submit-answer "42" 1 2026 1)
                        (advent-browse-problem-page 2026 1) (advent-open-day 2026 1)
                        (advent-create-day 2026 1) (advent-today 2026 1) (advent-today)))
          (ert-info ((format "Calling %S" call))
            (let ((err (should-error (apply (car call) (cdr call)) :type 'user-error)))
              (should (string-match-p "2026-12-01.*05:00 UTC" (error-message-string err))))))
        (let ((default-directory (expand-file-name "year2026/day01/" advent-root-dir))
              (buffer-file-name nil))
          (should-not (file-exists-p default-directory))
          (make-directory default-directory t)
          (should-not (advent--context-year-day))
          (let ((err (should-error (advent-fetch-input) :type 'user-error)))
            (should (string-match-p "2026-12-01.*05:00 UTC" (error-message-string err)))))))))

(ert-deftest advent-prompt-caps-day-default-for-selected-year ()
  ;; In Los Angeles the local default is still the final day of 2024.
  (let ((time (encode-time 0 0 5 1 12 2025 t))
        (advent-timezone "America/Los_Angeles")
        defaults)
    (cl-letf (((symbol-function 'current-time) (lambda () time))
              ((symbol-function 'read-number)
               (lambda (prompt default)
                 (push default defaults)
                 (if (string= prompt "Year: ") 2025 default))))
      (should (equal (advent--prompt-year-day time) '(2025 1)))
      (should (equal (nreverse defaults) '(2024 1))))))

(ert-deftest advent-prompt-offers-no-day-default-for-unreleased-year ()
  (let ((time (encode-time 0 0 12 26 11 2026 t)))
    (cl-letf (((symbol-function 'current-time) (lambda () time))
              ((symbol-function 'read-number)
               (lambda (prompt default)
                 (if (string= prompt "Year: ") 2026
                   (should-not default)
                   1))))
      (let ((err (should-error (advent--prompt-year-day time) :type 'user-error)))
        (should (string-match-p "2026-12-01.*05:00 UTC" (error-message-string err)))))))

(ert-deftest advent-open-day-visits-selected-pair ()
  "Open the chosen day using the configured layout and completion labels."
  (ert-with-temp-directory advent-root-dir
    (let ((advent-year-dir-format "y%d")
          (advent-day-dir-format "d%02d")
          (advent-open-day-format "%04d/%02d")
          (time (encode-time 0 0 12 5 12 2024 t))
          (expected '("2023/05" "2024/05"))
          opened)
      (dolist (dir '("y2023/d05" "y2024/d05" "y2024/d06"))
        (make-directory (expand-file-name dir advent-root-dir) t))
      (cl-letf (((symbol-function 'current-time) (lambda () time))
                ((symbol-function 'completing-read)
                 (lambda (_prompt choices _predicate require-match _initial _history default)
                   (should require-match)
                   (should (equal (all-completions "" choices) expected))
                   (should (equal default (car (last expected))))
                   "2023/05"))
                ((symbol-function 'dired) (lambda (dir) (setq opened dir) 'dired-result)))
        (ert-with-message-capture messages
          (should (eq (advent-open-day) 'dired-result))
          (should (string-empty-p messages)))
        (should (equal (directory-file-name opened)
                       (expand-file-name "y2023/d05" advent-root-dir)))
        (setq time (encode-time 0 0 5 6 12 2024 t)
              expected '("2023/05" "2024/05" "2024/06"))
        (advent-open-day)))))

(ert-deftest advent-open-day-missing-directory-names-puzzle-and-path ()
  (ert-with-temp-directory advent-root-dir
    (let ((advent-open-day-format "%d/%02d"))
      (should (equal (error-message-string
                      (should-error (advent-open-day 2024 5) :type 'user-error))
                     (format (concat "2024/05 - Directory does not exist at %s. "
                                     "Use M-x advent-create-day to create it")
                             (expand-file-name "year2024/day05" advent-root-dir)))))))

(ert-deftest advent-fetch-input-outside-day-errors-before-network ()
  "Outside a day directory, fetching the input fails without any request."
  (advent-test--outside-day
   (cl-letf (((symbol-function 'advent--write-url-to-file)
              (lambda (&rest _) (error "network must not be called"))))
     (should-error (advent-fetch-input) :type 'user-error))))

(ert-deftest advent-submit-answer-outside-day-errors-before-prompting ()
  "Outside a day directory, submitting fails before asking for an answer."
  (advent-test--outside-day
   (cl-letf (((symbol-function 'read-string)
              (lambda (&rest _) (error "must not prompt for the answer")))
             ((symbol-function 'completing-read)
              (lambda (&rest _) (error "must not prompt for the level"))))
     (should-error (call-interactively #'advent-submit-answer)
                   :type 'user-error))))

(ert-deftest advent-missing-context-error-names-the-fix ()
  "The missing-context error tells the user how to get out of the situation."
  (advent-test--outside-day
   (let ((msg (should-error (advent--ensure-context-or-error nil nil)
                            :type 'user-error)))
     (should (string-match-p "advent-open-day" (error-message-string msg))))))

(ert-deftest advent-context-from-day-dir-fills-missing-args ()
  "Inside a day directory, the context supplies year and day."
  (let* ((root (make-temp-file "aoc-root-" t))
         (advent-root-dir root)
         (daydir (expand-file-name "year2024/day05/" root))
         (default-directory daydir)
         (buffer-file-name nil))
    (make-directory daydir t)
    (should (equal (advent--ensure-context-or-error nil nil) '(2024 5)))))

(ert-deftest advent-browse-problem-page-outside-day-prompts ()
  "Browsing works outside a day directory by prompting for year and day."
  (advent-test--outside-day
   (let ((years-and-days '(2024 5)) prompts opened)
     (cl-letf (((symbol-function 'read-number)
                (lambda (prompt &rest _)
                  (push prompt prompts)
                  (pop years-and-days)))
               ((symbol-function 'eww-browse-url)
                (lambda (url &rest _) (setq opened url))))
       (ert-with-message-capture messages
         (advent-browse-problem-page)
         (should (string-empty-p messages)))
       (should (equal (nreverse prompts) '("Year: " "Day for 2024: ")))
       (should (equal opened "https://adventofcode.com/2024/day/5"))))))

(ert-deftest advent-browse-problem-page-prefers-prefix-or-explicit-pair ()
  (let (opened)
    (cl-letf (((symbol-function 'advent--context-year-day) (lambda (&rest _) '(2023 1)))
              ((symbol-function 'advent--prompt-year-day) (lambda (_) '(2024 5)))
              ((symbol-function 'eww-browse-url) (lambda (url) (setq opened url))))
      (advent-browse-problem-page)
      (should (equal opened (advent--problem-url 2023 1)))
      (let ((current-prefix-arg '(4)))
        (call-interactively #'advent-browse-problem-page))
      (should (equal opened (advent--problem-url 2024 5)))
      (advent-browse-problem-page 2022 2)
      (should (equal opened (advent--problem-url 2022 2))))))

(defmacro advent-test--recording-fetch (dst-var &rest body)
  "Run BODY with network and UI stubbed; record the input path in DST-VAR."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'advent--ensure-cookie-or-error) #'ignore)
             ((symbol-function 'advent--write-url-to-file)
              (lambda (_url file &rest _) (setq ,dst-var file) file))
             ((symbol-function 'find-file-other-window) #'ignore))
     ,@body))

(ert-deftest advent-fetch-input-without-root-errors-before-network ()
  "Fetching without a configured root names the missing setting."
  (let ((advent-root-dir nil)
        written)
    (advent-test--recording-fetch written
      (dolist (args '(nil (2024 5)))
        (let ((err (should-error (apply #'advent-fetch-input args) :type 'user-error)))
          (should (string-suffix-p "Set advent-root-dir to your Advent of Code solutions directory"
                                   (error-message-string err)))))
      (should-not written))))

(ert-deftest advent-fetch-input-explicit-day-writes-under-root ()
  "With explicit year/day, the input is saved under `advent-root-dir'."
  (advent-test--outside-day
   (let ((advent-input-file-name "puzzle.txt") written)
     (advent-test--recording-fetch written
       (cl-letf (((symbol-function 'advent--context-year-day)
                  (lambda () (ert-fail "Looked up context for an explicit pair"))))
         (ert-with-message-capture messages
           (advent-fetch-input 2024 5)
           (should (equal messages "Y2024/D05 - Downloaded puzzle.txt\n")))))
     (should (equal written
                    (expand-file-name "year2024/day05/puzzle.txt" root))))))

(ert-deftest advent-fetch-input-existing-input-opens-without-cookie-or-network ()
  "An input already on disk is opened without checking the cookie or downloading."
  (advent-test--outside-day
   (let ((input (expand-file-name "year2024/day05/input.txt" root))
         opened)
     (make-directory (file-name-directory input) t)
     (with-temp-file input (insert "1 2 3\n"))
     (cl-letf (((symbol-function 'advent--ensure-cookie-or-error)
                (lambda () (error "cookie must not be checked")))
               ((symbol-function 'advent--write-url-to-file)
                (lambda (&rest _) (error "network must not be called")))
               ((symbol-function 'find-file-other-window)
                (lambda (file &rest _) (setq opened file))))
       (ert-with-message-capture messages
         (advent-fetch-input 2024 5)
         (should (string-empty-p messages))))
     (should (equal opened input)))))

(defun advent-test--input-response (&rest _)
  "Return a successful response as if retrieved by url.el."
  (let ((buffer (generate-new-buffer " *input*")))
    (with-current-buffer buffer (insert "HTTP/1.1 200 OK\nContent-Type: text/plain\n\ninput"))
    buffer))

(defmacro advent-test--with-eww (&rest body)
  "Run BODY with an isolated EWW buffer, solutions root and HTTP responses."
  (declare (indent 0))
  `(ert-with-temp-directory advent-root-dir
     (let ((eww-retrieve-command 'sync)
           (eww-auto-rename-buffer nil)
           (url-setup-done t)
           (advent-new-files nil))
       (ert-with-buffer-renamed ("*eww*")
         (save-window-excursion
           (delete-other-windows)
           (cl-letf (((symbol-function 'url-retrieve-synchronously) #'advent-test--input-response)
                     ((symbol-function 'url-cookie-retrieve) #'ignore)
                     ((symbol-function 'y-or-n-p) #'ignore))
             (unwind-protect
                 (progn ,@body)
               (dolist (buffer (buffer-list))
                 (with-current-buffer buffer
                   (when (and (or buffer-file-name (derived-mode-p 'dired-mode))
                              (string-prefix-p advent-root-dir default-directory))
                     (kill-buffer buffer)))))))))))

(ert-deftest advent-day-actions-run-in-order-and-preserve-command-results ()
  (advent-test--with-eww
    (let* ((dir (expand-file-name "year2024/day05" advent-root-dir))
           events
           (record (lambda (event year day directory)
                     (should (equal (list year day directory) (list 2024 5 dir)))
                     (should (file-directory-p directory))
                     (push event events)
                     event))
           (advent-mode-on-open-functions
            (list (apply-partially record 'open-first) (apply-partially record 'open-last)))
           (advent-mode-on-create-functions
            (list (apply-partially record 'create) #'advent-day-action-run-open-functions
                  #'advent-day-action-open-problem-alongside (apply-partially record 'after))))
      (cl-letf (((symbol-function 'advent-day-action-open-problem-alongside)
                 (apply-partially record 'page)))
        (should (eq (advent-create-day 2024 5) 'page))
        (should (equal (nreverse events) '(create open-first open-last page after)))
        (dolist (command '(advent-open-day advent-create-day advent-today))
          (setq events nil)
          (should (eq (funcall command 2024 5)
                      (and (eq command 'advent-open-day) 'open-last)))
          (should (equal (nreverse events) '(open-first open-last))))))))

(ert-deftest advent-day-actions-can-leave-a-day-empty-and-unvisited ()
  (advent-test--with-eww
    (let ((advent-mode-on-create-functions nil)
          (advent-mode-on-open-functions (list (lambda (&rest _) (ert-fail "Unexpected open"))))
          (advent-new-files '("starter"))
          (dir (expand-file-name "year2024/day05" advent-root-dir))
          (origin (current-buffer))
          (windows (window-list)))
      (with-temp-file (expand-file-name "starter" advent-root-dir) (insert "template"))
      (should-not (advent-today 2024 5))
      (should (directory-empty-p dir))
      (let ((advent-mode-on-open-functions nil))
        (should-not (advent-open-day 2024 5)))
      (should (eq origin (current-buffer)))
      (should (equal windows (window-list))))))

(ert-deftest advent-day-actions-stop-both-lists-on-error ()
  (advent-test--with-eww
    (let* ((unexpected (lambda (&rest _) (ert-fail "Ran an action after an error")))
           (advent-mode-on-open-functions
            (list (lambda (&rest _) (user-error "Cannot open solution")) unexpected))
           (advent-mode-on-create-functions
            (list #'advent-day-action-run-open-functions unexpected)))
      (should (equal (should-error (advent-create-day 2024 5) :type 'user-error)
                     '(user-error "Cannot open solution"))))))

(ert-deftest advent-day-actions-read-settings-from-the-invoking-buffer ()
  (advent-test--with-eww
    (let* ((other (current-buffer))
           (dir (expand-file-name "2024/d05" advent-root-dir))
           (solution (expand-file-name "main.rs" dir)))
      (with-temp-file (expand-file-name "main.rs" advent-root-dir) (insert "starter"))
      (with-temp-buffer
        (setq-local advent-year-dir-format "%04d"
                    advent-day-dir-format "d%02d"
                    advent-new-files '("main.rs")
                    advent-mode-on-open-functions
                    (list (lambda (_year _day directory)
                            (should (eq other (current-buffer)))
                            (find-file (expand-file-name "main.rs" directory))))
                    advent-mode-on-create-functions
                    (cons (lambda (&rest _) (switch-to-buffer other))
                          (remq 'advent-day-action-offer-input advent-mode-on-create-functions)))
        (advent-create-day 2024 5)
        (should (derived-mode-p 'eww-mode))
        (should (equal default-directory (file-name-as-directory dir)))
        (let ((buffer (get-file-buffer solution)))
          (should buffer)
          (should (equal (with-current-buffer buffer (buffer-string)) "starter"))
          (should (get-buffer-window buffer)))))))

(ert-deftest advent-create-day-reuses-eww-alongside-the-new-directory ()
  (advent-test--with-eww
    ;; Let EWW create its first buffer from the day 4 Dired buffer.
    (kill-buffer "*eww*")
    (advent-create-day 2024 4)
    (let ((page (current-buffer))
          (dir (expand-file-name "year2024/day05/" advent-root-dir)))
      (should (equal (advent--context-year-day) '(2024 4)))
      (advent-create-day 2024 5)
      (should (eq page (window-buffer (selected-window))))
      (should (get-buffer-window (dired-find-buffer-nocreate dir)))
      (should (equal (eww-current-url) "https://adventofcode.com/2024/day/5"))
      (should (equal default-directory dir))
      (should (equal (advent--context-year-day) '(2024 5))))))

(ert-deftest advent-today-reused-eww-enters-the-solutions-repo ()
  (advent-test--with-eww
    (let ((global-advent-mode t)
          (advent-year-dir-format "%04d")
          (advent-day-dir-format "puzzle-%02d")
          (dir (expand-file-name "2024/puzzle-05/" advent-root-dir)))
      (eww-browse-url "https://example.org/")
      (let ((page (current-buffer)))
        (should-not advent-mode)
        (advent-today 2024 5)
        (should (eq page (current-buffer)))
        (should (get-buffer-window (dired-find-buffer-nocreate dir)))
        (should (equal default-directory dir))
        (should (equal (advent--context-year-day) '(2024 5)))
        (should advent-mode)))))

(ert-deftest advent-browse-problem-page-without-a-local-day ()
  (advent-test--with-eww
    (let ((previous (expand-file-name "year2024/day04/" advent-root-dir))
          (missing (expand-file-name "year2024/day05/" advent-root-dir)))
      (make-directory previous t)
      (eww-browse-url "https://adventofcode.com/2024/day/4")
      (setq-local default-directory previous)
      (advent-browse-problem-page 2024 5)
      (should (equal (eww-current-url) "https://adventofcode.com/2024/day/5"))
      (should (equal default-directory advent-root-dir))
      (should-not (advent--context-year-day))
      (should-not (file-exists-p missing))
      (let ((advent-root-dir nil))
        (advent-browse-problem-page 2024 6)
        (should (equal (eww-current-url) "https://adventofcode.com/2024/day/6"))
        (should-not (advent--context-year-day))))))

(ert-deftest advent-create-day-downloads-input-on-acceptance ()
  (advent-test--with-eww
    (let ((advent-open-day-format "AoC %d/%02d")
          (advent-new-files '("absent.el"))
          (dir (expand-file-name "year2024/day05/" advent-root-dir))
          prompts warnings urls)
      (cl-letf (((symbol-function 'advent--prompt-year-day) (lambda (_) '(2024 5)))
                ((symbol-function 'y-or-n-p) (lambda (prompt) (push prompt prompts) t))
                ((symbol-function 'warn)
                 (lambda (fmt &rest args) (push (apply #'format fmt args) warnings)))
                ((symbol-function 'eww-browse-url) (lambda (url) (push url urls) 'page-result))
                ((symbol-function 'advent--ensure-cookie-or-error) #'ignore))
        (with-temp-buffer
          (setq-local advent-input-file-name "puzzle.txt")
          (ert-with-message-capture messages
            (should (eq (call-interactively #'advent-create-day) 'page-result))
            (should (equal messages (concat "AoC 2024/05 - Created solution directory\n"
                                            "AoC 2024/05 - Downloaded puzzle.txt\n"))))
          (should (equal buffer-file-name (expand-file-name "puzzle.txt" dir)))
          (should (equal (buffer-string) "input")))
        (advent-today 2024 5)
        (should (eq (current-buffer) (dired-find-buffer-nocreate dir)))
        (should (equal urls '("https://adventofcode.com/2024/day/5")))
        (should (equal prompts '("AoC 2024/05 - Download and open the input file? ")))
        (should (equal warnings
                       (list (format "AoC 2024/05 - Template file not found: %s"
                                     (expand-file-name "absent.el" advent-root-dir)))))))))

(ert-deftest advent-fetch-input-failed-write-has-no-confirmation ()
  (ert-with-temp-directory advent-root-dir
    (cl-letf (((symbol-function 'advent--ensure-cookie-or-error) #'ignore)
              ((symbol-function 'url-retrieve-synchronously) #'advent-test--input-response)
              ((symbol-function 'write-region)
               (lambda (&rest _) (signal 'file-error '("Disk full")))))
      (ert-with-message-capture messages
        (should (equal (should-error (advent-fetch-input 2024 5) :type 'file-error)
                       '(file-error "Disk full")))
        (should (string-empty-p messages))))))

(ert-deftest advent-fetch-input-missing-cookie-names-puzzle-and-login ()
  (ert-with-temp-directory advent-root-dir
    (let ((url-setup-done t) (advent-open-day-format "%d#%02d") prompt)
      (cl-letf (((symbol-function 'url-cookie-retrieve) #'ignore)
                ((symbol-function 'y-or-n-p) (lambda (p) (setq prompt p) nil)))
        (let ((err (should-error (advent-fetch-input 2024 5) :type 'user-error)))
          (should (string-prefix-p "2024#05 - AoC session cookie missing." prompt))
          (should (equal (error-message-string err)
                         "2024#05 - No AoC session cookie set; run M-x advent-login")))))))

(provide 'command-context-test)
;;; command-context-test.el ends here
