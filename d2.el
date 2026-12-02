(provide 'd2)

(require 'map)
(defun parse-input (s)
  (string-split (string-trim s) "" t))
(defun load-file (fn)
  (with-temp-buffer
    (insert-file-contents fn)
    (buffer-string)))

(defun inp ()
  (parse-input (load-file "input")))

;; Dumb but .w
(defun codemap ()
  (map-into (seq-map-indexed #'cons "roygbv") 'hash-table))

(defun letter-dist (codemap o n)
  (let ((l (hash-table-count codemap)))
    (if (equal n o)
        l
      (if (< n o)
          (+ (- l o) n)
        (- n o)))))


(defun solve (codemap program)
  (cdr
   (seq-reduce
    (lambda (acc item)
      (let* ((idx (car acc))
             (dist (cdr acc))
             (newdist (gethash (string-to-char item) codemap)))
        (cons newdist (+ dist (letter-dist codemap idx newdist)))))
    program '(0 . 0))))

(defun sort-by-custom-order (order-str target-str)
  "Sort characters in TARGET-STR based on their index in ORDER-STR."
  (concat
   (sort (string-to-list target-str)
         (lambda (a b)
           (< (seq-position order-str a) (seq-position order-str b))))))

(require 'dash)
(defun input ()
  (string-trim (load-file "input")))


(defun p1 ()
  (solve (codemap) (parse-input (input))))
(defun p2 ()
  (seq-max
   (mapcar
    (lambda (order-str)
      (solve (codemap) (parse-input (sort-by-custom-order order-str (input)))))
    (mapcar #'concat (-permutations (string-to-list "roygbv"))))))


(with-current-buffer (get-buffer-create "day1baby")
  (erase-buffer)
  (let ((p1))
    (insert "hello it's advent of code and i'm learning elisp \n")
    (insert (format "%d" (p1)))
    (insert "\n\n")
    (insert (format "%d" (p2))))
