;;; csv-wasm-test.el --- Index contracts -*- lexical-binding: t; -*-
(require 'ert)
(require 'csv-wasm)

(ert-deftest csv-wasm-text-guest-package ()
  (should (equal (file-name-extension csv-wasm--module) "wat"))
  (should (file-readable-p csv-wasm--module))
  (should-not (file-exists-p (concat (file-name-sans-extension csv-wasm--module)
                                   ".wasm"))))

(ert-deftest csv-wasm-logical-records ()
  (let* ((csv-wasm--chunk-size 1)
         (row "1;\"éλ\n🥝;\"\"two\"\"\"\r\n")
         (index (csv-wasm-open (concat "\nID;label\r\n" row "2;last") ?\; t)))
    (unwind-protect
        (progn
          (should (= (csv-wasm-index-count index) 3))
          (should (= (csv-wasm-index-columns index) 2))
          (should (equal (csv-wasm-slice index 2 50) "2;last"))
          (should (equal (csv-wasm-slice index 1 1) row))
          (should (equal (csv-wasm-slice index 3 2) ""))
          (should (csv-wasm-numeric-p index 0))
          (should-not (csv-wasm-numeric-p index 1))
          (should-error (csv-wasm-slice index -1 1) :type 'user-error))
      (csv-wasm-close index))
    (csv-wasm-close index)
    (should-error (csv-wasm-slice index 0 1) :type 'user-error)))

(ert-deftest csv-wasm-types-and-width ()
  (let ((index (csv-wasm-open "name\tval\tblank\n.4\t2e+3\t\n 1. \t-9\t \t3\n\n\"\"\n5e\t\"+1\"\t" ?\t t)))
    (unwind-protect
        (progn
          (should (= (csv-wasm-index-count index) 4))
          (should (= (csv-wasm-index-columns index) 4))
          (should (equal (mapcar (lambda (i) (csv-wasm-numeric-p index i)) '(0 1 2 3))
                         '(nil t nil t))))
      (csv-wasm-close index))))

(ert-deftest csv-wasm-empty-and-invalid ()
  (let ((index (csv-wasm-open "" ?,)))
    (unwind-protect
        (should (equal (csv-wasm-slice index 0 1) ""))
      (csv-wasm-close index)))
  (should-error (csv-wasm-open "a,\"b" ?,) :type 'user-error)
  (should-error (csv-wasm-open (make-string 1024 ?,) ?,) :type 'wasm-runtime-error))

(ert-deftest csv-wasm-large-and-independent ()
  (let* ((a (csv-wasm-open (make-string 600000 ?1) ?,))
         (b (csv-wasm-open "a,b\n1,2" ?,)))
    (unwind-protect
        (progn (should (equal (csv-wasm-slice b 1 1) "1,2"))
               (should (= (length (csv-wasm-slice a 0 1)) 600000)))
      (csv-wasm-close a)
      (csv-wasm-close b))))
