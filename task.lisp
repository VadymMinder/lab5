;;; STRUCTURE DEFINITIONS

(defstruct project
  id
  name
  domain
  budget)

(defstruct model
  id
  name
  type
  project-id)

;;; HELPER FUNCTIONS

(defun split-csv-line (line)
  "Split a CSV line into a list of strings"
  (loop with result = nil
        with start = 0
        for pos = (position #\, line :start start)
        do (push (subseq line start pos) result)
        if pos
          do (setf start (1+ pos))
        else
          return (nreverse result)))

(defun parse-int (s)
  (parse-integer s))

;;; CSV READING

(defun read-csv (path parser)
  "Read a CSV file and return a list of records"
  (with-open-file (in path)
    (read-line in nil) ;; skip header
    (loop for line = (read-line in nil)
          while line
          collect (funcall parser (split-csv-line line)))))

;;; RECORD PARSERS

(defun parse-project (row)
  (make-project
   :id (parse-int (first row))
   :name (second row)
   :domain (third row)
   :budget (parse-int (fourth row))))

(defun parse-model (row)
  (make-model
   :id (parse-int (first row))
   :name (second row)
   :type (third row)
   :project-id (parse-int (fourth row))))

;;; SELECT

(defun select (path parser)
  "Return a lambda function for table selection"
  (lambda (&key id name domain type project-id)
    (remove-if-not
     (lambda (rec)
       (and
        (if id
            (= id (slot-value rec 'id))
            t)
        (if name
            (string= name (slot-value rec 'name))
            t)
        (if domain
            (and (slot-boundp rec 'domain)
                 (string= domain (slot-value rec 'domain)))
            t)
        (if type
            (and (slot-boundp rec 'type)
                 (string= type (slot-value rec 'type)))
            t)
        (if project-id
            (and (slot-boundp rec 'project-id)
                 (= project-id (slot-value rec 'project-id)))
            t)))
     (read-csv path parser))))

;;; WRITE TO FILE

(defun write-records (path records printer)
  "Write a list of records to a file"
  (with-open-file (out path
                       :direction :output
                       :if-exists :supersede)
    (dolist (r records)
      (format out "~a~%" (funcall printer r)))))

;;; CONVERSIONS

(defun struct->hash (obj slots)
  "Structure -> hash table"
  (let ((ht (make-hash-table :test #'equal)))
    (dolist (s slots)
      (setf (gethash s ht) (slot-value obj s)))
    ht))

(defun hash->alist (ht)
  "Hash table -> association list"
  (loop for k being the hash-keys of ht
        collect (cons k (gethash k ht))))

(defun alist->hash (alist)
  "Association list -> hash table"
  (let ((ht (make-hash-table :test #'equal)))
    (dolist (p alist)
      (setf (gethash (car p) ht) (cdr p)))
    ht))

;;; PRETTY PRINT

(defun print-project (p)
  (format nil
          "Project ~a [id=~a], domain=~a, budget=~a"
          (project-name p)
          (project-id p)
          (project-domain p)
          (project-budget p)))

(defun print-model (m)
  (format nil
          "Model ~a [id=~a], type=~a, project-id=~a"
          (model-name m)
          (model-id m)
          (model-type m)
          (model-project-id m)))

;;; TEST CASES

(defun assert-true (condition message)
  (if condition
      (format t "[OK] ~a~%" message)
      (error "[FAIL] ~a" message)))

;;; 1. CSV READING TEST

(defun test-read-csv ()
  (let ((projects (read-csv "projects.csv" #'parse-project))
        (models   (read-csv "models.csv" #'parse-model)))
    (assert-true (= (length projects) 3)
                 "Projects CSV read (3 records)")
    (assert-true (= (length models) 3)
                 "Models CSV read (3 records)")))

;;; 2. SELECT TEST WITHOUT FILTERS

(defun test-select-all ()
  (let* ((select-projects (select "projects.csv" #'parse-project))
         (select-models   (select "models.csv" #'parse-model)))
    (assert-true (= (length (funcall select-projects)) 3)
                 "Select all projects")
    (assert-true (= (length (funcall select-models)) 3)
                 "Select all models")))

;;; 3. SELECT TEST WITH FILTERS

(defun test-select-filter ()
  (let* ((select-projects (select "projects.csv" #'parse-project))
         (select-models   (select "models.csv" #'parse-model)))
    (assert-true (= (length (funcall select-projects :domain "Healthcare")) 1)
                 "Filter projects by domain")
    (assert-true (= (length (funcall select-models :type "LLM")) 2)
                 "Filter models by type")
    (assert-true (= (length (funcall select-models :project-id 1)) 1)
                 "Filter models by project-id")))

;;; 4. PRETTY PRINT TEST

(defun test-pretty-print ()
  (let* ((project (first (read-csv "projects.csv" #'parse-project)))
         (model   (first (read-csv "models.csv" #'parse-model))))
    (assert-true (stringp (print-project project))
                 "Pretty-print project returns string")
    (assert-true (stringp (print-model model))
                 "Pretty-print model returns string")))

;;; 5. CONVERSION TEST

(defun test-conversions ()
  (let* ((project (first (read-csv "projects.csv" #'parse-project)))
         (hash (struct->hash project '(id name domain budget)))
         (alist (hash->alist hash))
         (hash2 (alist->hash alist)))
    (assert-true (= (gethash 'id hash2) 1)
                 "Struct -> hash -> alist -> hash (id preserved)")
    (assert-true (string= (gethash 'name hash2) "ChatGPT")
                 "Name preserved after conversions")))

;;; 6. FILE WRITE TEST

(defun test-write-file ()
  (let* ((select-projects (select "projects.csv" #'parse-project))
         (records (funcall select-projects :domain "Education")))
    (write-records "output.txt" records #'print-project)
    (with-open-file (in "output.txt")
      (assert-true (read-line in nil)
                   "Output file written successfully"))))

;;; 7. RUN ALL TESTS

(defun run-all-tests ()
  (format t "~%--- RUNNING TESTS ---~%")
  (test-read-csv)
  (test-select-all)
  (test-select-filter)
  (test-pretty-print)
  (test-conversions)
  (test-write-file)
  (format t "--- ALL TESTS PASSED ---~%"))
