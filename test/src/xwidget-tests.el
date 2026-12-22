;;; xwidget-tests.el --- Tests for xwidget.c  -*- lexical-binding: t -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; This file is part of GNU Emacs.

;; GNU Emacs is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; GNU Emacs is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with GNU Emacs.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Tests for the agent-repl page primitives: `xwidget-webkit-attach-hidden',
;; the `script-message' event and `xwidget-webkit-process-id'.  They need a
;; graphical frame, so they are skipped in batch mode.

;;; Code:

(require 'ert)
(require 'xwidget)
(require 'url-util)

(defconst xwidget-tests--wait-limit 20
  "Seconds `xwidget-tests--wait-for' waits for a page.
Measured 2026-12-14: a page's first script round trip takes under 2 seconds
on an idle host.")

(defun xwidget-tests--available-p ()
  "Non-nil when this Emacs can show a webkit xwidget."
  (and (featurep 'xwidget-internal)
       (featurep 'xwidget-agent-repl-pages)
       (display-graphic-p)))

(defun xwidget-tests--wait-for (predicate)
  "Wait until PREDICATE returns non-nil and return its value.
Fail the test after `xwidget-tests--wait-limit' seconds.
Xwidget events are special events, which only `read-event' dispatches."
  (let ((deadline (+ (float-time) xwidget-tests--wait-limit))
        value)
    (while (and (not (setq value (funcall predicate)))
                (< (float-time) deadline))
      (read-event nil nil 0.05))
    (or value (ert-fail "Timed out waiting for the page"))))

(defmacro xwidget-tests--with-xwidget (spec &rest body)
  "Run BODY with (VAR WINDOW) in SPEC bound to a new xwidget and window.
The xwidget lives in a scratch buffer, and is killed afterwards."
  (declare (indent 1))
  `(let* ((buf (generate-new-buffer " *xwidget-tests*"))
          ;; WebKit reports a page hidden while its frame is occluded.
          (_ (progn (raise-frame)
                    (select-frame-set-input-focus (selected-frame))))
          (,(car spec) (with-current-buffer buf
                         (make-xwidget 'webkit nil 300 200 nil buf)))
          (_ (xwidget-put ,(car spec) 'callback #'xwidget-webkit-callback))
          (,(cadr spec) (selected-window)))
     (unwind-protect (progn ,@body)
       (when (xwidget-live-p ,(car spec)) (kill-xwidget ,(car spec)))
       (kill-buffer buf))))

(defun xwidget-tests--eval-js (xwidget script)
  "Return the result of evaluating SCRIPT in XWIDGET's page."
  (let (result done)
    (xwidget-webkit-execute-script xwidget script
                                   (lambda (r) (setq result r done t)))
    (xwidget-tests--wait-for (lambda () done))
    result))

(defun xwidget-tests--load-and-wait (xwidget html)
  "Load HTML into XWIDGET and wait until the page runs its scripts."
  ;; `xwidget-webkit-load-html' exists only in GTK builds.
  (xwidget-webkit-goto-uri
   xwidget (concat "data:text/html;charset=utf-8,"
                   (url-hexify-string html)))
  (xwidget-tests--wait-for
   (lambda ()
     (equal (xwidget-tests--eval-js xwidget "document.readyState")
            "complete"))))

;;; kill-xwidget

(ert-deftest xwidget-tests-kill-xwidget-is-not-live ()
  (skip-unless (xwidget-tests--available-p))
  (xwidget-tests--with-xwidget (xw _win)
    (should (xwidget-live-p xw))
    (kill-xwidget xw)
    (should-not (xwidget-live-p xw))
    (should-error (xwidget-webkit-process-id xw) :type 'wrong-type-argument)))

;;; Killed xwidgets are never drawn

(defun xwidget-tests--killed-message-count ()
  "Return how many killed-xwidget messages *Messages* holds."
  (with-current-buffer "*Messages*"
    (save-excursion
      (goto-char (point-min))
      (let ((n 0))
        (while (search-forward
                "xwidget: a killed xwidget is displayed in buffer" nil t)
          (setq n (1+ n)))
        n))))

(ert-deftest xwidget-tests-killed-xwidget-display-spec-draws-nothing ()
  (skip-unless (xwidget-tests--available-p))
  (xwidget-tests--with-xwidget (xw win)
    (let ((buf (generate-new-buffer "xwidget-tests-killed-display"))
          (before (xwidget-tests--killed-message-count)))
      (kill-xwidget xw)
      (unwind-protect
          (progn
            (with-current-buffer buf
              (insert "a" (propertize " " 'display (list 'xwidget :xwidget xw))
                      "b"))
            (set-window-buffer win buf)
            (redisplay t)
            (redisplay t)
            ;; Nothing was drawn, and the killed xwidget took no room.
            (should-not (xwidget-view-lookup xw win))
            (should (< (car (window-text-pixel-size win 1 2)) 20))
            ;; Logged once for the xwidget, naming the buffer.
            (should (= (1+ before) (xwidget-tests--killed-message-count)))
            (with-current-buffer "*Messages*"
              (save-excursion
                (goto-char (point-min))
                (should (search-forward
                         (format "xwidget: a killed xwidget is displayed in buffer %s"
                                 (buffer-name buf))
                         nil t)))))
        (kill-buffer buf)))))

(ert-deftest xwidget-tests-killed-xwidget-calls-signal ()
  (skip-unless (xwidget-tests--available-p))
  (xwidget-tests--with-xwidget (xw win)
    (kill-xwidget xw)
    (should-error (xwidget-resize xw 10 10) :type 'wrong-type-argument)
    (should-error (xwidget-webkit-execute-script xw "1")
                  :type 'wrong-type-argument)
    (should-error (xwidget-webkit-attach-hidden xw win)
                  :type 'wrong-type-argument)
    (should-not (xwidget-view-lookup xw win))))

;;; Xwidgets that fill their window

(defun xwidget-tests--text-area-size (window)
  "Return the pixel size of WINDOW's text area, as (WIDTH HEIGHT)."
  (let ((edges (window-inside-pixel-edges window)))
    (list (- (nth 2 edges) (nth 0 edges)) (- (nth 3 edges) (nth 1 edges)))))

(defmacro xwidget-tests--with-filling-shown (spec &rest body)
  "Run BODY with (VAR WINDOW) in SPEC bound to a filling xwidget and its window.
The xwidget is made 300x200 and shown in a new window beside the selected
one, whose buffer holds nothing else."
  (declare (indent 1))
  (let ((buf (make-symbol "buf")))
    `(xwidget-tests--with-xwidget (,(car spec) _win)
       (xwidget-set-fills-window ,(car spec))
       (save-window-excursion
         (delete-other-windows)
         (let ((,buf (generate-new-buffer "xwidget-tests-filling"))
               (,(cadr spec) (split-window nil nil 'right)))
           (unwind-protect
               (progn
                 (with-current-buffer ,buf
                   (setq mode-line-format nil)
                   (insert (propertize " " 'display
                                       (list 'xwidget :xwidget ,(car spec)))))
                 (set-window-buffer ,(cadr spec) ,buf)
                 (redisplay t)
                 ,@body)
             (kill-buffer ,buf)))))))

(ert-deftest xwidget-tests-filling-xwidget-is-drawn-at-its-windows-size ()
  (skip-unless (xwidget-tests--available-p))
  (xwidget-tests--with-filling-shown (xw win)
    (should (equal (xwidget-size-request xw)
                   (xwidget-tests--text-area-size win)))))

(ert-deftest xwidget-tests-filling-xwidget-follows-its-windows-size ()
  (skip-unless (xwidget-tests--available-p))
  (xwidget-tests--with-filling-shown (xw win)
    (let ((before (xwidget-size-request xw)))
      (window-resize win -7 t t)
      (redisplay t)
      (should-not (equal before (xwidget-size-request xw)))
      (should (equal (xwidget-size-request xw)
                     (xwidget-tests--text-area-size win)))
      ;; A shorter window, too.
      (set-window-buffer (split-window win -5 'below)
                         (get-buffer "*Messages*"))
      (redisplay t)
      (should (equal (xwidget-size-request xw)
                     (xwidget-tests--text-area-size win))))))

(ert-deftest xwidget-tests-filling-xwidget-is-placed-on-its-window ()
  (skip-unless (xwidget-tests--available-p))
  (xwidget-tests--with-filling-shown (xw win)
    (let ((info (xwidget-view-info (xwidget-view-lookup xw win)))
          (edges (window-inside-pixel-edges win))
          (size (xwidget-tests--text-area-size win)))
      ;; [X Y CLIP-RIGHT CLIP-BOTTOM CLIP-TOP CLIP-LEFT]
      (should (equal (append info nil)
                     (list (nth 0 edges) (nth 1 edges)
                           (nth 0 size) (nth 1 size) 0 0))))))

(ert-deftest xwidget-tests-filling-xwidget-takes-each-windows-size ()
  (skip-unless (xwidget-tests--available-p))
  (xwidget-tests--with-filling-shown (xw win)
    ;; Shown in another window of another size, with no resize asked for.
    (let ((buf (window-buffer win))
          (other (split-window win -9 'below)))
      (set-window-buffer win (get-buffer "*Messages*"))
      (redisplay t)
      (set-window-buffer other buf)
      (redisplay t)
      (should (equal (xwidget-size-request xw)
                     (xwidget-tests--text-area-size other))))))

(ert-deftest xwidget-tests-filling-xwidget-ignores-a-refused-window ()
  "A second window showing the xwidget is refused it, and does not size it."
  (skip-unless (and (xwidget-tests--available-p) (eq window-system 'ns)))
  (xwidget-tests--with-filling-shown (xw win)
    (let ((other (split-window win -5 'below)))
      (redisplay t)
      (should (eq (window-buffer other) (window-buffer win)))
      (should-not (xwidget-view-lookup xw other))
      ;; The refusal's message resizes the echo area during redisplay, and
      ;; Emacs draws the window at its settled size once it is idle.
      (xwidget-tests--wait-for
       (lambda ()
         (equal (xwidget-size-request xw)
                (xwidget-tests--text-area-size win)))))))

(ert-deftest xwidget-tests-filling-xwidget-refuses-a-size ()
  (skip-unless (xwidget-tests--available-p))
  (xwidget-tests--with-filling-shown (xw win)
    (should-error (xwidget-resize xw 50 60) :type 'error)
    (should (equal (xwidget-size-request xw)
                   (xwidget-tests--text-area-size win)))))

(ert-deftest xwidget-tests-filling-xwidget-attaches-at-the-windows-size ()
  (skip-unless (xwidget-tests--available-p))
  (xwidget-tests--with-xwidget (xw win)
    (xwidget-set-fills-window xw)
    (xwidget-webkit-attach-hidden xw win)
    (should (equal (xwidget-size-request xw)
                   (xwidget-tests--text-area-size win)))))

(ert-deftest xwidget-tests-lay-out-in-window ()
  (skip-unless (xwidget-tests--available-p))
  (xwidget-tests--with-xwidget (xw win)
    ;; Only a filling xwidget is laid out by its window.
    (should-not (xwidget-fills-window-p xw))
    (should-error (xwidget-lay-out-in-window xw win) :type 'error)
    (should (equal (xwidget-size-request xw) '(300 200)))
    (xwidget-set-fills-window xw)
    (should (xwidget-fills-window-p xw))
    (should (xwidget-lay-out-in-window xw win))
    (should (equal (xwidget-size-request xw)
                   (xwidget-tests--text-area-size win)))
    (should-not (xwidget-lay-out-in-window xw win))))

(ert-deftest xwidget-tests-filling-errors ()
  (skip-unless (xwidget-tests--available-p))
  (xwidget-tests--with-xwidget (xw win)
    (kill-xwidget xw)
    (should-error (xwidget-set-fills-window xw) :type 'wrong-type-argument)
    (should-error (xwidget-fills-window-p xw) :type 'wrong-type-argument)
    (should-error (xwidget-lay-out-in-window xw win)
                  :type 'wrong-type-argument)))

(ert-deftest xwidget-tests-fills-window-feature ()
  (skip-unless (featurep 'xwidget-internal))
  (should (featurep 'xwidget-fills-window)))

;;; xwidget-webkit-attach-hidden

(ert-deftest xwidget-tests-attach-hidden-errors ()
  (skip-unless (xwidget-tests--available-p))
  (xwidget-tests--with-xwidget (xw win)
    (should-error (xwidget-webkit-attach-hidden nil win)
                  :type 'wrong-type-argument)
    (should-error (xwidget-webkit-attach-hidden xw nil)
                  :type 'wrong-type-argument)
    (let ((dead (split-window)))
      (delete-window dead)
      (should-error (xwidget-webkit-attach-hidden xw dead)
                    :type 'wrong-type-argument))
    (let ((killed (with-current-buffer (window-buffer win)
                    (make-xwidget 'webkit nil 10 10 nil (current-buffer)))))
      (kill-xwidget killed)
      (should-error (xwidget-webkit-attach-hidden killed win)
                    :type 'wrong-type-argument))
    (should-not (xwidget-view-lookup xw win))))

(ert-deftest xwidget-tests-attach-hidden-creates-hidden-view ()
  (skip-unless (xwidget-tests--available-p))
  (xwidget-tests--with-xwidget (xw win)
    (should-not (xwidget-view-lookup xw win))
    (xwidget-webkit-attach-hidden xw win)
    (let ((view (xwidget-view-lookup xw win)))
      (should (xwidget-view-p view))
      (should (eq (xwidget-view-model view) xw))
      (should (eq (xwidget-view-window view) win))
      ;; Attaching again reuses the view.
      (xwidget-webkit-attach-hidden xw win)
      (should (eq view (xwidget-view-lookup xw win)))
      ;; Redisplay with the xwidget absent keeps the view.
      (redisplay t)
      (should (eq view (xwidget-view-lookup xw win))))))

(ert-deftest xwidget-tests-attach-hidden-shown-elsewhere-errors ()
  (skip-unless (xwidget-tests--available-p))
  (xwidget-tests--with-xwidget (xw win)
    (save-window-excursion
      (delete-other-windows)
      (let* ((other (split-window))
             (buf (window-buffer win)))
        (with-current-buffer (generate-new-buffer " *xwidget-tests-shown*")
          (insert " ")
          (put-text-property 1 2 'display (list 'xwidget :xwidget xw))
          (set-window-buffer other (current-buffer))
          (redisplay t)
          (should-error (xwidget-webkit-attach-hidden xw win)
                        :type 'error)
          (should-not (xwidget-view-lookup xw win))
          ;; Once hidden in the other window, the view moves.
          (erase-buffer)
          (redisplay t)
          (xwidget-webkit-attach-hidden xw win)
          (should (xwidget-view-p (xwidget-view-lookup xw win)))
          (set-window-buffer other buf)
          (kill-buffer (current-buffer)))))))

;;; Visibility of a hidden-attached page

(defun xwidget-tests--wait-until-visible (xwidget)
  "Wait until XWIDGET's page reports it is visible.
WebKit learns that the raised frame is no longer occluded a moment after
`raise-frame'."
  (xwidget-tests--wait-for
   (lambda ()
     (equal (xwidget-tests--eval-js xwidget "document.visibilityState")
            "visible"))))

(defconst xwidget-tests--count-frames-script
  "window.__frames = 0;
   (function tick () { window.__frames++; requestAnimationFrame (tick); })();
   1"
  "Script counting the page's animation frames in `window.__frames'.")

(defun xwidget-tests--frames-in-a-second (xwidget)
  "Return how many animation frames XWIDGET's page ran in one second."
  (xwidget-tests--eval-js xwidget xwidget-tests--count-frames-script)
  (let ((deadline (+ (float-time) 1.0)))
    (while (< (float-time) deadline)
      (read-event nil nil 0.05)))
  (xwidget-tests--eval-js xwidget "window.__frames"))

(ert-deftest xwidget-tests-attached-page-is-visible ()
  (skip-unless (xwidget-tests--available-p))
  (xwidget-tests--with-xwidget (xw win)
    (xwidget-webkit-attach-hidden xw win)
    (xwidget-tests--load-and-wait xw "<html><body>page</body></html>")
    (xwidget-tests--wait-until-visible xw)))

(ert-deftest xwidget-tests-attached-page-runs-animation-frames ()
  (skip-unless (xwidget-tests--available-p))
  (xwidget-tests--with-xwidget (xw win)
    (xwidget-webkit-attach-hidden xw win)
    (xwidget-tests--load-and-wait xw "<html><body>page</body></html>")
    (xwidget-tests--wait-until-visible xw)
    (should (> (xwidget-tests--frames-in-a-second xw) 20))))

(ert-deftest xwidget-tests-detached-page-is-hidden ()
  (skip-unless (xwidget-tests--available-p))
  (xwidget-tests--with-xwidget (xw _win)
    (xwidget-tests--load-and-wait xw "<html><body>page</body></html>")
    (should (equal (xwidget-tests--eval-js xw "document.visibilityState")
                   "hidden"))
    (should (< (xwidget-tests--frames-in-a-second xw) 5))))

;;; The agentRepl script message channel

(defun xwidget-tests--collect-messages (xwidget)
  "Return a function giving the script messages XWIDGET has received.
Install a callback on XWIDGET that records each message body."
  (let (messages)
    (xwidget-put xwidget 'callback
                 (lambda (xw type)
                   (if (eq type 'script-message)
                       (setq messages
                             (append messages (list (nth 3 last-input-event))))
                     (xwidget-webkit-callback xw type))))
    (lambda () messages)))

(ert-deftest xwidget-tests-script-message-delivered ()
  (skip-unless (xwidget-tests--available-p))
  (xwidget-tests--with-xwidget (xw win)
    (xwidget-webkit-attach-hidden xw win)
    (let ((messages (xwidget-tests--collect-messages xw)))
      (xwidget-tests--load-and-wait
       xw "<html><body>page</body></html>")
      (xwidget-tests--eval-js
       xw "(function () {
             var h = window.webkit.messageHandlers.agentRepl;
             h.postMessage('hello é');
             h.postMessage(42);
             h.postMessage({a: [1, 'x']});
             return 'sent';
           })()")
      (xwidget-tests--wait-for (lambda () (= 3 (length (funcall messages)))))
      (should (equal (funcall messages)
                     (list "hello é" "42" "{\"a\":[1,\"x\"]}"))))))

(ert-deftest xwidget-tests-script-message-event-shape ()
  (skip-unless (xwidget-tests--available-p))
  (xwidget-tests--with-xwidget (xw win)
    (let (event)
      (xwidget-put xw 'callback
                   (lambda (xw type)
                     (if (eq type 'script-message)
                         (setq event last-input-event)
                       (xwidget-webkit-callback xw type))))
      (xwidget-tests--load-and-wait xw "<html><body>page</body></html>")
      (xwidget-tests--eval-js
       xw "window.webkit.messageHandlers.agentRepl.postMessage('x'); 1")
      (xwidget-tests--wait-for (lambda () event))
      (should (equal event (list 'xwidget-event 'script-message xw "x"))))))

;;; xwidget-webkit-process-id

(ert-deftest xwidget-tests-process-id-errors ()
  (skip-unless (xwidget-tests--available-p))
  (should-error (xwidget-webkit-process-id nil) :type 'wrong-type-argument)
  (should-error (xwidget-webkit-process-id (selected-window))
                :type 'wrong-type-argument))

(ert-deftest xwidget-tests-process-id-names-web-process ()
  (skip-unless (xwidget-tests--available-p))
  (xwidget-tests--with-xwidget (xw win)
    (xwidget-webkit-attach-hidden xw win)
    (xwidget-tests--load-and-wait xw "<html><body>page</body></html>")
    (let ((pid (xwidget-tests--wait-for
                (lambda () (xwidget-webkit-process-id xw)))))
      (should (integerp pid))
      (should (> pid 0))
      (should (process-attributes pid))
      (should (/= pid (emacs-pid))))))

(ert-deftest xwidget-tests-process-ids-differ-per-xwidget ()
  (skip-unless (xwidget-tests--available-p))
  (xwidget-tests--with-xwidget (a win)
    (xwidget-tests--with-xwidget (b _)
      (xwidget-webkit-attach-hidden a win)
      (xwidget-webkit-attach-hidden b win)
      (xwidget-tests--load-and-wait a "<html><body>a</body></html>")
      (xwidget-tests--load-and-wait b "<html><body>b</body></html>")
      (should-not (equal (xwidget-webkit-process-id a)
                         (xwidget-webkit-process-id b))))))

(ert-deftest xwidget-tests-agent-repl-pages-feature ()
  (skip-unless (featurep 'xwidget-internal))
  (should (featurep 'xwidget-agent-repl-pages))
  (should (fboundp 'xwidget-webkit-attach-hidden))
  (should (fboundp 'xwidget-webkit-process-id)))

;;; xwidget-tests.el ends here
