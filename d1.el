(defun parse-input (s)
  (mapcar
   (lambda (x) (string-to-number x)) (string-split (string-trim s) "\n")))

(defun load-file (fn)
  (with-temp-buffer
    (insert-file-contents fn)
    (buffer-string)))

(defun inp ()
  (parse-input (load-file "input")))


(defun inp ()
  '(57 57 55 57 76 78 57 45 43 78 43 76 43 78 57 45 57 76 43 43 76))

(defun counter (sequence &optional test)
  "Copied this ngl"
  (let ((counts (make-hash-table :test (or test #'equal))))
    (seq-doseq (element sequence)
      (cl-incf (gethash element counts 0)))
    counts))

(defun counter->alist (counts comp)
  (let (pairs)
    (maphash (lambda (key value) (push (cons key value) pairs)) counts)
    (sort pairs (lambda (a b) (funcall comp (cdr a) (cdr b))))))


(defun solve (op)
  (seq-reduce
   (lambda (x y) (* x y))
   (mapcar
    (lambda (x) (car x)) (take 3 (counter->alist (counter (inp)) op)))
   1))


(with-current-buffer (get-buffer-create "day1baby")
  (erase-buffer)
  (let ((p1))
    (insert "hello it's advent of code and i'm learning elisp \n")
    (insert (format "%d" (solve #'>)))
    (insert "\n\n")
    (insert (format "%d" (solve #'<)))))
