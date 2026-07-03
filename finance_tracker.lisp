;;;; Personal Finance Tracker - Common Lisp Implementation
;;;; CSC 453: Advanced Programming Language - Term Project
;;;; Paradigm: Functional + Multi-paradigm
;;;; Run with: sbcl --script finance_tracker.lisp

;;; ─────────────────────────────────────────────
;;;  Global State
;;; ─────────────────────────────────────────────

(defparameter *monthly-income* 0.0
  "User's monthly income in SAR.")

(defparameter *transactions* '()
  "List of all transaction records.")

(defparameter *next-id* 1
  "Auto-incrementing transaction ID.")

(defparameter *data-file* "transactions_lisp.json"
  "File to persist transaction data.")

(defparameter *categories*
  '("Food" "Transportation" "Shopping" "Health" "Education" "Entertainment" "Other")
  "Available expense categories.")

;;; ─────────────────────────────────────────────
;;;  Utility Functions
;;; ─────────────────────────────────────────────

(defun make-transaction (id amount date category description)
  "Create a transaction as an association list (alist)."
  (list (cons :id id)
        (cons :amount amount)
        (cons :date date)
        (cons :category category)
        (cons :description description)))

(defun get-field (transaction key)
  "Retrieve a field value from a transaction alist."
  (cdr (assoc key transaction)))

(defun today-string ()
  "Return today's date as YYYY-MM-DD string."
  (multiple-value-bind (sec min hr day mon yr)
      (decode-universal-time (get-universal-time))
    (declare (ignore sec min hr))
    (format nil "~4d-~2,'0d-~2,'0d" yr mon day)))

(defun valid-date-p (date-str)
  "Validate date string format YYYY-MM-DD."
  (and (= (length date-str) 10)
       (char= (char date-str 4) #\-)
       (char= (char date-str 7) #\-)))

(defun string-starts-with (str prefix)
  "Check if STR starts with PREFIX."
  (and (>= (length str) (length prefix))
       (string= (subseq str 0 (length prefix)) prefix)))

(defun read-positive-float (prompt)
  "Prompt user for a positive float, loop until valid."
  (loop
    (format t "~a" prompt)
    (finish-output)
    (let* ((line (read-line))
           (val (ignore-errors (parse-float line))))
      (if (and val (> val 0))
          (return val)
          (format t "Invalid input. Please enter a positive number.~%")))))

(defun parse-float (str)
  "Parse a string to float, return nil on failure."
  (ignore-errors (read-from-string str)))

(defun read-line-trimmed ()
  "Read a line and trim whitespace."
  (string-trim '(#\Space #\Tab #\Return #\Newline) (read-line)))

;;; ─────────────────────────────────────────────
;;;  Data Persistence (simple text format)
;;; ─────────────────────────────────────────────

(defun save-data ()
  "Save all data to file in a readable Lisp format."
  (with-open-file (out *data-file* :direction :output
                                   :if-exists :supersede
                                   :if-does-not-exist :create)
    (format out "~s~%" (list :income *monthly-income*
                             :next-id *next-id*
                             :transactions *transactions*))))

(defun load-data ()
  "Load data from file if it exists."
  (when (probe-file *data-file*)
    (with-open-file (in *data-file* :direction :input)
      (let ((stored (read in nil nil)))
        (when stored
          (setf *monthly-income* (getf stored :income 0.0))
          (setf *next-id* (getf stored :next-id 1))
          (setf *transactions* (getf stored :transactions '())))))))

;;; ─────────────────────────────────────────────
;;;  Transaction Functions
;;; ─────────────────────────────────────────────

(defun add-transaction ()
  "Interactively add a new expense transaction."
  (format t "~%--- Add New Transaction ---~%")
  (let ((amount (read-positive-float "Enter amount (SAR): ")))

    ;; Date input
    (let ((date-str
           (loop
             (format t "Enter date (YYYY-MM-DD) or press Enter for today: ")
             (finish-output)
             (let ((input (read-line-trimmed)))
               (if (string= input "")
                   (return (today-string))
                   (if (valid-date-p input)
                       (return input)
                       (format t "Invalid date format. Use YYYY-MM-DD.~%")))))))

      ;; Category selection
      (format t "Categories:~%")
      (loop for cat in *categories*
            for i from 1
            do (format t "  ~a. ~a~%" i cat))
      (let ((category
             (loop
               (format t "Select category number: ")
               (finish-output)
               (let* ((line (read-line-trimmed))
                      (num (ignore-errors (parse-integer line))))
                 (if (and num (>= num 1) (<= num (length *categories*)))
                     (return (nth (1- num) *categories*))
                     (format t "Enter a number between 1 and ~a.~%" (length *categories*)))))))

        (format t "Enter description (optional): ")
        (finish-output)
        (let ((description (read-line-trimmed)))
          (let ((trans (make-transaction *next-id* amount date-str category description)))
            (setf *transactions* (append *transactions* (list trans)))
            (incf *next-id*)
            (save-data)
            (format t "~%✓ Transaction added: ~a - SAR ~,2f on ~a~%"
                    category amount date-str)))))))

(defun view-transactions ()
  "Display all transactions in a formatted table."
  (format t "~%--- All Transactions ---~%")
  (if (null *transactions*)
      (format t "No transactions recorded yet.~%")
      (progn
        (format t "~5a ~12a ~15a ~14a ~a~%"
                "ID" "Date" "Category" "Amount (SAR)" "Description")
        (format t "~65a~%" (make-string 65 :initial-element #\-))
        (dolist (trans *transactions*)
          (format t "~5a ~12a ~15a ~14,2f ~a~%"
                  (get-field trans :id)
                  (get-field trans :date)
                  (get-field trans :category)
                  (get-field trans :amount)
                  (get-field trans :description))))))

(defun find-transaction-by-id (id)
  "Return transaction with given ID, or nil."
  (find id *transactions* :key (lambda (trans) (get-field trans :id))))

(defun edit-transaction ()
  "Edit an existing transaction by ID."
  (view-transactions)
  (when (null *transactions*) (return-from edit-transaction))
  (format t "~%Enter transaction ID to edit: ")
  (finish-output)
  (let* ((id-str (read-line-trimmed))
         (id (ignore-errors (parse-integer id-str)))
         (trans (when id (find-transaction-by-id id))))
    (unless trans
      (format t "Transaction not found.~%")
      (return-from edit-transaction))
    (format t "Editing: ~a - SAR ~,2f on ~a~%"
            (get-field trans :category)
            (get-field trans :amount)
            (get-field trans :date))
    (format t "Press Enter to keep current value.~%~%")

    ;; Update amount
    (format t "New amount [~,2f]: " (get-field trans :amount))
    (finish-output)
    (let ((new-amt (read-line-trimmed)))
      (unless (string= new-amt "")
        (let ((val (ignore-errors (parse-float new-amt))))
          (when (and val (> val 0))
            (setf (cdr (assoc :amount trans)) val)))))

    ;; Update date
    (format t "New date [~a]: " (get-field trans :date))
    (finish-output)
    (let ((new-date (read-line-trimmed)))
      (when (and (not (string= new-date "")) (valid-date-p new-date))
        (setf (cdr (assoc :date trans)) new-date)))

    ;; Update category
    (format t "Categories:~%")
    (loop for cat in *categories* for i from 1 do
      (format t "  ~a. ~a~%" i cat))
    (format t "New category number [~a]: " (get-field trans :category))
    (finish-output)
    (let* ((new-cat-str (read-line-trimmed))
           (num (ignore-errors (parse-integer new-cat-str))))
      (when (and num (>= num 1) (<= num (length *categories*)))
        (setf (cdr (assoc :category trans)) (nth (1- num) *categories*))))

    ;; Update description
    (format t "New description [~a]: " (get-field trans :description))
    (finish-output)
    (let ((new-desc (read-line-trimmed)))
      (unless (string= new-desc "")
        (setf (cdr (assoc :description trans)) new-desc)))

    (save-data)
    (format t "✓ Transaction updated successfully.~%")))

(defun delete-transaction ()
  "Delete a transaction by its ID."
  (view-transactions)
  (when (null *transactions*) (return-from delete-transaction))
  (format t "~%Enter transaction ID to delete: ")
  (finish-output)
  (let* ((id-str (read-line-trimmed))
         (id (ignore-errors (parse-integer id-str)))
         (original-len (length *transactions*)))
    (setf *transactions*
          (remove-if (lambda (trans) (= (get-field trans :id) id)) *transactions*))
    (if (< (length *transactions*) original-len)
        (progn (save-data) (format t "✓ Transaction deleted.~%"))
        (format t "Transaction not found.~%"))))

;;; ─────────────────────────────────────────────
;;;  Summary / Reports
;;; ─────────────────────────────────────────────

(defun daily-summary ()
  "Display total spending for a given day."
  (format t "Enter date for daily summary (YYYY-MM-DD): ")
  (finish-output)
  (let* ((date-str (read-line-trimmed))
         (day-trans (remove-if-not
                     (lambda (trans) (string= (get-field trans :date) date-str))
                     *transactions*))
         (total (reduce #'+ day-trans :key (lambda (trans) (get-field trans :amount)) :initial-value 0.0)))
    (format t "~%--- Daily Summary: ~a ---~%" date-str)
    (if (null day-trans)
        (format t "No transactions on this date.~%")
        (progn
          (dolist (trans day-trans)
            (format t "  ~15a SAR ~,2f  ~a~%"
                    (get-field trans :category)
                    (get-field trans :amount)
                    (get-field trans :description)))
          (format t "~%  Total Spent : SAR ~,2f~%" total)))))

(defun monthly-summary ()
  "Display monthly income, spending, balance, and savings."
  (format t "Enter month (YYYY-MM): ")
  (finish-output)
  (let* ((month-str (read-line-trimmed))
         (month-trans (remove-if-not
                       (lambda (trans) (string-starts-with (get-field trans :date) month-str))
                       *transactions*))
         (total-spent (reduce #'+ month-trans
                              :key (lambda (trans) (get-field trans :amount))
                              :initial-value 0.0))
         (remaining (- *monthly-income* total-spent))
         (savings-pct (if (> *monthly-income* 0)
                          (* (/ remaining *monthly-income*) 100)
                          0.0)))
    (format t "~%--- Monthly Summary: ~a ---~%" month-str)
    (format t "  Monthly Income   : SAR ~,2f~%" *monthly-income*)
    (format t "  Total Spent      : SAR ~,2f~%" total-spent)
    (format t "  Remaining Balance: SAR ~,2f~%" remaining)
    (format t "  Estimated Savings: ~,1f%~%" savings-pct)

    ;; Category breakdown using functional reduce
    (when month-trans
      (let ((cat-totals
             (reduce (lambda (acc trans)
                       (let* ((cat (get-field trans :category))
                              (amt (get-field trans :amount))
                              (existing (assoc cat acc :test #'string=)))
                         (if existing
                             (progn (incf (cdr existing) amt) acc)
                             (cons (cons cat amt) acc))))
                     month-trans
                     :initial-value '())))
        (format t "~%  Spending by Category:~%")
        (dolist (entry (sort cat-totals #'> :key #'cdr))
          (format t "    ~15a SAR ~,2f  (~,1f%)~%"
                  (car entry)
                  (cdr entry)
                  (if (> total-spent 0)
                      (* (/ (cdr entry) total-spent) 100)
                      0.0)))))))

;;; ─────────────────────────────────────────────
;;;  Income Setup
;;; ─────────────────────────────────────────────

(defun set-income ()
  "Set or update the user's monthly income."
  (let ((income (read-positive-float "Enter your monthly income (SAR): ")))
    (setf *monthly-income* income)
    (save-data)
    (format t "✓ Monthly income set to SAR ~,2f~%" income)))

;;; ─────────────────────────────────────────────
;;;  Main Menu Loop
;;; ─────────────────────────────────────────────

(defun print-menu ()
  (format t "~%--- Main Menu ---~%")
  (format t "1. Add Transaction~%")
  (format t "2. View All Transactions~%")
  (format t "3. Edit Transaction~%")
  (format t "4. Delete Transaction~%")
  (format t "5. Daily Summary~%")
  (format t "6. Monthly Summary~%")
  (format t "7. Update Monthly Income~%")
  (format t "8. Exit~%"))

(defun main ()
  (load-data)
  (format t "==================================================~%")
  (format t "   Personal Finance Tracker~%")
  (format t "   CSC 453 - Common Lisp Implementation~%")
  (format t "==================================================~%")

  (when (= *monthly-income* 0.0)
    (format t "~%Welcome! Let's start by setting your monthly income.~%")
    (set-income))

  (loop
    (print-menu)
    (format t "Select an option (1-8): ")
    (finish-output)
    (let ((choice (read-line-trimmed)))
      (cond
        ((string= choice "1") (add-transaction))
        ((string= choice "2") (view-transactions))
        ((string= choice "3") (edit-transaction))
        ((string= choice "4") (delete-transaction))
        ((string= choice "5") (daily-summary))
        ((string= choice "6") (monthly-summary))
        ((string= choice "7") (set-income))
        ((string= choice "8")
         (format t "Goodbye! Stay on budget!~%")
         (return))
        (t (format t "Invalid option. Please enter 1-8.~%"))))))

;; Entry point
(main)
