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
    (should-not (xwidget-live-p xw))))

;;; xwidget-tests.el ends here
