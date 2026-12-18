;;; csv-wasm.el --- Index delimited text for random access -*- lexical-binding: t; -*-

;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (wasm-runtime "0.7"))

;;; Commentary:
;; Keep the UTF-8 snapshot in Emacs and the logical row offsets in a
;; private guest.  Close each index after its last page.

;;; Code:
(require 'cl-lib)
(require 'wasm-runtime)

(defconst csv-wasm--module
  (expand-file-name "csv-index.wat" (file-name-directory (or load-file-name buffer-file-name))))
(defconst csv-wasm--chunk-size 16384)

(cl-defstruct (csv-wasm-index (:constructor csv-wasm--index))
  core bytes count columns)

(defun csv-wasm-open (text separator &optional header)
  "Index TEXT with ASCII field SEPARATOR and return a new index.
When HEADER is non-nil exclude the first record from numeric inference.
The count includes the header.  Empty single-field rows are skipped.
Call `csv-wasm-close' when finished."
  (unless (memq separator '(?, ?\t ?\;))
    (user-error "Expected comma, tab or semicolon"))
  (let* ((bytes (encode-coding-string text 'utf-8-unix))
         (length (length bytes))
         (core (wasm-load csv-wasm--module))
         (count 0)
         done)
    (unwind-protect
        (progn
          (cl-loop for start from 0 below length by csv-wasm--chunk-size
                   for end = (min length (+ start csv-wasm--chunk-size))
                   do (setq count
                            (wasm-call core "feed" (substring bytes start end)
                                       separator (if header 1 0) (if (= end length) 1 0))))
          (when (< count 0) (user-error "Unclosed CSV quote"))
          (setq done (csv-wasm--index :core core :bytes bytes :count count
                                      :columns (wasm-call core "width"))))
      (unless done (wasm-unload core)))))

(defun csv-wasm-close (index)
  "Release INDEX and its snapshot.  Repeated calls are safe."
  (when-let* ((core (csv-wasm-index-core index)))
    (wasm-unload core)
    (setf (csv-wasm-index-core index) nil (csv-wasm-index-bytes index) nil)))

(defun csv-wasm--core (index)
  (or (csv-wasm-index-core index) (user-error "CSV index is closed")))

(defun csv-wasm-numeric-p (index column)
  "Return non-nil if zero-based COLUMN in INDEX has only numbers and blanks.
At least one nonblank value is required."
  (unless (and (natnump column) (< column (csv-wasm-index-columns index)))
    (user-error "Invalid CSV column"))
  (= 1 (wasm-call (csv-wasm--core index) "numeric" column)))

(defun csv-wasm-slice (index offset limit)
  "Return raw text for up to LIMIT records from zero-based OFFSET in INDEX.
The slice can contain interleaved blank lines.  An offset beyond the
last row returns the empty string."
  (unless (and (natnump offset) (natnump limit)) (user-error "Invalid CSV range"))
  (let ((core (csv-wasm--core index))
        (count (csv-wasm-index-count index)))
    (if (or (>= offset count) (zerop limit)) ""
      (decode-coding-string
       (substring (csv-wasm-index-bytes index)
                  (wasm-call core "at" offset)
                  (wasm-call core "at" (min count (+ offset limit))))
       'utf-8-unix))))

(provide 'csv-wasm)
;;; csv-wasm.el ends here
