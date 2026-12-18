;;; table-view-csv.el --- View CSV/TSV files with table-view -*- lexical-binding: t; -*-

;; Author: Dmitry Akatov <akatovda@gmail.com>

;;; Commentary:
;; Render a CSV (or TSV / semicolon-separated) file as a `table-view':
;;
;;   M-x table-view-csv            view the current file buffer, else prompt
;;   M-x table-view-csv-find-file  prompt for a file and view it
;;   M-x table-view-csv-view-buffer  view the current buffer
;;
;; The delimiter is sniffed from the first record (comma / tab / semicolon).  The
;; first row is treated as a header (see `table-view-csv-header'); columns whose
;; every value parses as a number get numeric sorting and right alignment.
;; Large inputs can use a WebAssembly index for offset paging.

;;; Code:

(require 'table-view)
(require 'cl-lib)
(require 'subr-x)

(defgroup table-view-csv nil
  "View CSV files with table-view." :group 'table-view :prefix "table-view-csv-")

(defcustom table-view-csv-header t
  "When non-nil, treat the first row as a header of column names." :type 'boolean)

(defcustom table-view-csv-wasm-threshold (* 256 1024)
  "Minimum input bytes for indexed paging, or nil to always use Lisp."
  :type '(choice (const nil) natnum))

(declare-function csv-wasm-open "csv-wasm" (text separator &optional header))
(declare-function csv-wasm-close "csv-wasm" (index))
(declare-function csv-wasm-index-count "csv-wasm" (index))
(declare-function csv-wasm-index-columns "csv-wasm" (index))
(declare-function csv-wasm-numeric-p "csv-wasm" (index column))
(declare-function csv-wasm-slice "csv-wasm" (index offset limit))

;;; Parsing

(defun table-view-csv--sniff (text)
  "Count unquoted separators in the first nonempty record of TEXT."
  (let ((i (or (string-match "[^\r\n]" text) 0))
        (counts (list (cons ?, 0) (cons ?\t 0) (cons ?\; 0)))
        quoted)
    (while (and (setq i (string-match "[\"\n,\t;]" text i))
                (or quoted (/= (aref text i) ?\n)))
      (let ((char (aref text i)))
        (cond ((= char ?\") (setq quoted (not quoted)))
              ((not quoted) (cl-incf (cdr (assq char counts))))))
      (cl-incf i))
    (car (cl-reduce (lambda (a b) (if (> (cdr b) (cdr a)) b a)) counts))))

(defun table-view-csv--parse (text sep)
  "Parse TEXT as delimiter-SEP CSV into a list of records (lists of fields).
Fast-paths the quote-free common case; otherwise runs an RFC 4180 scanner that
honours quoted fields, \"\"-escaped quotes, and separators/newlines in quotes."
  (if (not (string-search "\"" text))
      (let ((re (regexp-quote (char-to-string sep))))
        (mapcar (lambda (l) (split-string l re))
                (split-string (string-trim-right text "[\r\n]+") "\r?\n")))
    (let ((i 0) (n (length text)) (records '()) (chars '()) (record '()) (q nil))
      (cl-flet ((field () (setq record (cons (apply #'string (nreverse chars)) record) chars '()))
                (row () (setq records (cons (nreverse record) records) record '())))
        (while (< i n)
          (let ((c (aref text i)))
            (cond
             (q (cond
                 ((and (eq c ?\") (< (1+ i) n) (eq (aref text (1+ i)) ?\"))
                  (push ?\" chars) (setq i (1+ i)))
                 ((eq c ?\") (setq q nil))
                 (t (push c chars))))
             ((eq c ?\") (setq q t))
             ((eq c sep) (field))
             ((eq c ?\r) nil)
             ((eq c ?\n) (field) (row))
             (t (push c chars))))
          (setq i (1+ i)))
        (when (or chars record) (field) (row))
        (nreverse records)))))

(defun table-view-csv--numeric-col-p (data i)
  "Non-nil when column I of DATA rows is present and entirely numeric."
  (let ((seen nil))
    (catch 'no
      (dolist (r data seen)
        (let ((v (and (nth i r) (string-trim (nth i r)))))
          (when (and v (not (string-empty-p v)))
            (setq seen t)
            (unless (string-match-p
                     "\\`[+-]?\\(?:[0-9]+\\.?[0-9]*\\|\\.[0-9]+\\)\\(?:[eE][+-]?[0-9]+\\)?\\'" v)
              (throw 'no nil))))))))

;;; Display

(defun table-view-csv--records (text sep)
  (cl-remove-if (lambda (r) (equal r '(""))) (table-view-csv--parse text sep)))

(defun table-view-csv--rows (records keys offset)
  (cl-loop for fields in records for id from offset collect
           `((id . ,(number-to-string id))
             (cells . ,(cl-loop for key in keys
                                collect (cons key (or (pop fields) "")))))))

(defun table-view-csv--columns (keys header numeric)
  (cl-loop for key in keys for i from 0
           for label = (pop header)
           collect (append `((key . ,(symbol-name key))
                             (header . ,(if (and label (not (string-empty-p label)))
                                            label (format "col%d" (1+ i)))))
                           (when (funcall numeric i)
                             '((type . "number") (align . "right"))))))

(defun table-view-csv--open-index (text sep)
  (when (and table-view-csv-wasm-threshold
             (>= (string-bytes text) table-view-csv-wasm-threshold)
             (fboundp 'table-view-set-page))
    (condition-case err
        (when (require 'csv-wasm nil t)
          (csv-wasm-open text sep table-view-csv-header))
      (error (message "CSV index unavailable, using Lisp (%s)" (error-message-string err))
             nil))))

(defun table-view-csv--query (rows sort filter)
  "Apply table-view's local ordering and filtering to all ROWS."
  (let ((table-view--rows rows)
        (table-view--page-fn nil)
        (table-view--sort-keys sort)
        (table-view--sorted nil)
        (table-view--filter filter)
        (table-view--narrowed nil)
        (table-view--filter-text-cache nil))
    (when sort (table-view--sort-rows))
    (vconcat (table-view--visible-rows))))

(defun table-view-csv--producer (index sep keys skip)
  "Make a page producer with a cache for the last full-table query."
  (let ((total (- (csv-wasm-index-count index) skip))
        query matches)
    (cl-labels ((read-rows (offset limit)
                  (table-view-csv--rows
                   (table-view-csv--records
                    (csv-wasm-slice index (+ skip offset) limit) sep)
                   keys offset)))
      (lambda (request)
        (let* ((buf (plist-get request :buffer))
               (offset (plist-get request :offset))
               (limit (plist-get request :limit))
               (sort (plist-get request :sort))
               (filter (plist-get request :filter))
               (key (and (or sort filter) (list sort filter table-view--spec))))
          (condition-case err
              (progn
                (unless (equal query key)
                  (setq matches (and key (table-view-csv--query (read-rows 0 total) sort filter))
                        query (copy-tree key)))
                (if matches
                    (let ((n (length matches)))
                      (table-view-set-page
                       buf (append (seq-subseq matches (min offset n) (min (+ offset limit) n)) nil)
                       :total n))
                  (table-view-set-page buf (read-rows offset limit) :total total)))
            (error (table-view-page-error buf (error-message-string err)))))))))

(defvar-local table-view-csv--index nil)

(defun table-view-csv--close ()
  (when table-view-csv--index
    (csv-wasm-close table-view-csv--index)
    (setq table-view-csv--index nil)))

(defun table-view-csv--display (name text &optional buffer)
  "Render TEXT as a table named NAME in BUFFER."
  (let* ((sep (table-view-csv--sniff text))
         (index (table-view-csv--open-index text sep))
         (target (or buffer (format "*csv: %s*" name))))
    (unwind-protect
        (let* ((records (table-view-csv--records
                         (if index (csv-wasm-slice index 0 1) text) sep))
               (_ (unless records (user-error "No CSV rows to display")))
               (header (and table-view-csv-header (car records)))
               (data (if header (cdr records) records))
               (width (if index (csv-wasm-index-columns index)
                        (cl-loop for row in records maximize (length row))))
               (keys (cl-loop for i below width collect (intern (format "c%d" i))))
               (columns (table-view-csv--columns
                         keys header (lambda (i) (if index (csv-wasm-numeric-p index i)
                                                 (table-view-csv--numeric-col-p data i)))))
               (spec `((title . ,name) (columns . ,columns))))
          (if (not index)
              (table-view-display target
                                  (cons (cons 'rows (table-view-csv--rows data keys 0)) spec) nil)
            (let* ((producer (table-view-csv--producer index sep keys (if header 1 0)))
                   (buf (table-view-display target spec nil nil producer)))
              (with-current-buffer buf
                (setq-local table-view-csv--index index)
                (add-hook 'kill-buffer-hook #'table-view-csv--close nil t)
                (add-hook 'change-major-mode-hook #'table-view-csv--close nil t)
                (setq index nil))
              buf)))
      (when index (csv-wasm-close index)))))

;;; Auto-mode: view a visited CSV file in place

(defvar-local table-view-csv--file nil
  "The CSV file this table view was rendered from, or nil.")

(defun table-view-csv--render-file (buffer file text)
  "Render TEXT as a table into BUFFER, backed by FILE.
Detaches BUFFER from the file so the rendered table cannot be saved over it,
and installs revert (`g') and raw-visit (`C-c C-c') bindings.  Re-establishes
these each time, since `table-view-mode' clears buffer-local state on render."
  (table-view-csv--display (if file (file-name-nondirectory file) (buffer-name buffer))
                           text buffer)
  (with-current-buffer buffer
    (setq-local table-view-csv--file file)
    (setq buffer-file-name nil)          ; a view, not the file -- no save-over
    (set-buffer-modified-p nil)
    (setq-local revert-buffer-function
                (lambda (&rest _)
                  (when file
                    (table-view-csv--render-file
                     buffer file
                     (with-temp-buffer (insert-file-contents file) (buffer-string))))))
    (local-set-key (kbd "C-c C-c") #'table-view-csv-visit-raw)))

;;;###autoload
(defun table-view-csv-mode ()
  "Show the visited CSV/TSV file as a read-only table-view.
For `auto-mode-alist'.  The buffer is detached from the file (so the table
cannot be saved over it); `g' reloads and `C-c C-c' opens the raw text."
  (interactive)
  (table-view-csv--render-file (current-buffer) buffer-file-name
                               (buffer-substring-no-properties (point-min) (point-max))))

;;;###autoload
(defun table-view-csv-visit-raw ()
  "Open the raw text of the CSV file backing this table view."
  (interactive)
  (if table-view-csv--file
      (find-file table-view-csv--file)
    (user-error "This view has no backing file")))

;;;###autoload
(defun table-view-csv-view-buffer (&optional buffer)
  "View BUFFER (default the current buffer) as a CSV table-view."
  (interactive)
  (let ((buf (or buffer (current-buffer))))
    (table-view-csv--display
     (buffer-name buf)
     (with-current-buffer buf (buffer-substring-no-properties (point-min) (point-max))))))

;;;###autoload
(defun table-view-csv-find-file (file)
  "Read FILE and view it as a CSV table-view."
  (interactive "fCSV file: ")
  (table-view-csv--display
   (file-name-nondirectory file)
   (with-temp-buffer (insert-file-contents file) (buffer-string))))

;;;###autoload
(defun table-view-csv ()
  "View a CSV as a table-view: the visited file buffer, else a prompted file."
  (interactive)
  (if buffer-file-name
      (table-view-csv-view-buffer)
    (call-interactively #'table-view-csv-find-file)))

(provide 'table-view-csv)
;;; table-view-csv.el ends here
