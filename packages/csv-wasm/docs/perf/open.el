;;; open.el --- Time the first rendered CSV page -*- lexical-binding: t; -*-
(require 'table-view-csv)
(require 'csv-wasm)

(defun csv-bench-open (text threshold)
  (garbage-collect)
  (let* ((table-view-csv-wasm-threshold threshold)
         (start (current-time))
         (buf (table-view-csv--display "benchmark" text))
         (ms (* 1000 (float-time (time-since start)))))
    (unwind-protect
        (with-current-buffer buf
          (unless (and (eq (not (null table-view-csv--index)) (not (null threshold)))
                       (not table-view--page-error)
                       (= (if threshold table-view--total (length table-view--rows)) 10000))
            (error "Wrong table or backend"))
          (list ms (seq-take table-view--rows 50) (alist-get 'columns table-view--spec)))
      (kill-buffer buf))))

(dolist (quoted '(nil t))
  (let* ((line (if quoted "17,\"München, \"\"Süd\"\"\nCity\",2026,123,USD,ok\r\n"
                 "17,Amsterdam,2026,123,USD,ok\n"))
         (text (concat "id,city,year,price,currency,status\n" (apply #'concat (make-list 10000 line)))))
    (dotimes (trial 8)
      (let (reference)
        (dolist (threshold (if (zerop (% trial 2)) '(0 nil) '(nil 0)))
          (let ((result (csv-bench-open text threshold)))
            (when (and reference (not (equal reference (cdr result)))) (error "Page mismatch"))
            (setq reference (cdr result))
            (princ (format "%s,%d,%s,%.4f\n" (if quoted "quoted" "plain") trial
                           (if threshold "wasm" "lisp") (car result)))))))))
