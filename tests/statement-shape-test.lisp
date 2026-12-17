(in-package #:sql-query/tests)

;;; Review 2026-12-17 (cl-stack#892): sql-query #24-#27, and quoting of
;;; identifiers and values.

(defclass plain-dialect (sql-dialect) ()
  (:documentation "Core defaults only: RETURNING allowed, ALTER actions split."))

(defclass combining-dialect (sql-dialect) ()
  (:documentation "Joins several ALTER TABLE actions with commas (PostgreSQL, MySQL)."))

(defmethod dialect-combines-alter-actions-p ((d combining-dialect)) t)

;;; #24: empty lists compile to the operator's identity

(deftest empty-in-and-or-compile-to-identity
  (let ((d (make-ansi-dialect)))
    (ok (equal "SELECT * FROM \"t\" WHERE (1 = 0)"
               (%sql (select (from :t) (where (apply #'sql-in :id nil))) d))
        "IN () is false")
    (ok (equal "SELECT * FROM \"t\" WHERE (1 = 1)"
               (%sql (select (from :t) (where (make-instance 'in-op :left (col :id) :values '() :not-p t))) d))
        "NOT IN () is true")
    (ok (equal "SELECT * FROM \"t\" WHERE (1 = 1)"
               (%sql (select (from :t) (where (apply #'sql-and nil))) d))
        "empty AND is true")
    (ok (equal "SELECT * FROM \"t\" WHERE (1 = 0)"
               (%sql (select (from :t) (where (apply #'sql-or nil))) d))
        "empty OR is false")
    (ok (equal "SELECT * FROM \"t\" WHERE (\"id\" IN (1, 2))"
               (%sql (select (from :t) (where (sql-in :id 1 2))) d))
        "non-empty IN unchanged")))

(deftest empty-in-keeps-params-in-step
  (multiple-value-bind (sql params)
      (compile-sql (select (from :t)
                           (where (sql-and (:= :a (bindparam :x 1))
                                           (apply #'sql-in (bindparam :y 2) nil)
                                           (:= :b (bindparam :z 3)))))
                   :dialect (make-ansi-dialect))
    (ok (= 2 (cl:count #\? sql)))
    (ok (equal '(1 3) params) "the dropped operand binds nothing")))

;;; #25: a row of NULLs is one row

(deftest sql-values-null-rows
  (ok (equal "INSERT INTO \"t\" VALUES (NULL)" (%sql (insert-into :t (sql-values nil)))))
  (ok (equal "INSERT INTO \"t\" VALUES (NULL, NULL)" (%sql (insert-into :t (sql-values nil nil)))))
  (ok (equal "INSERT INTO \"t\" VALUES (1, NULL), (NULL, NULL)"
             (%sql (insert-into :t (sql-values '(1 nil) '(nil nil))))))
  (ok (equal "INSERT INTO \"t\" VALUES (1, NULL)" (%sql (insert-into :t (sql-values 1 nil)))))
  (ok (equal "INSERT INTO \"t\" VALUES (NULL, NULL)"
             (%sql (insert-into :t (sql-values-row nil nil)))))
  (ok (equal "INSERT INTO \"t\" VALUES ((1 + 2))"
             (%sql (insert-into :t (sql-values-row '(:+ 1 2)))))
      "a list cell is an expression, not a row")
  (ok (equal "INSERT INTO \"t\" VALUES (NULL), (2)"
             (%sql (insert-into :t (sql-values-rows '(nil) '(2))))))
  (ok (signals (sql-values-rows) 'sql-query-error)))

;;; #26: DELETE ... RETURNING, and clauses a statement cannot emit

(deftest delete-returning
  (ok (equal "DELETE FROM \"t\" WHERE (\"id\" = 1) RETURNING \"id\""
             (%sql (delete-from :t (where (:= :id 1)) (returning :id))
                   (make-instance 'plain-dialect))))
  (ok (signals (%sql (delete-from :t (where (:= :id 1)) (returning :id)))
               'sql-dialect-unsupported)
      "ANSI refuses RETURNING"))

(defclass toy-modifier-clause (sql-extension sql-clause) ())

(deftest statements-refuse-foreign-clauses
  (ok (signals (select (sql-func :count :*) (from :t)) 'sql-query-error)
      "an expression is not a SELECT clause")
  (ok (signals (select (columns :a) (from :t) (sql-set (list :a 1))) 'sql-query-error))
  (ok (signals (delete-from :t (order-by :id)) 'sql-query-error))
  (ok (signals (delete-from :t (limit 1)) 'sql-query-error))
  (ok (signals (update :t (sql-set (list :a 1)) (order-by :id)) 'sql-query-error))
  (ok (signals (insert-into :t (sql-values 1) (where (:= :a 1))) 'sql-query-error))
  (ok (signals (update :t (sql-set (list :a 1)) (make-instance 'toy-modifier-clause))
               'sql-query-error)
      "UPDATE has no hook for extension clauses")
  (ok (typep (insert-into :t (make-instance 'toy-modifier-clause) (sql-values 1))
             'sql-statement)
      "INSERT passes extension clauses to its dialect hooks")
  (ok (equal "SELECT \"a\" FROM \"t\""
             (%sql (select (columns :a) nil (from :t) (when nil (where (:= :a 1))))))
      "NIL arguments are skipped")
  (ok (signals (merge-query (select (from :t)) (sql-set (list :a 1))) 'sql-query-error)
      "merge-query checks too"))

;;; #27: several ALTER actions never become two statements in one string

(defclass recording-connection (sql-protocol:sql-connection)
  ((log :initform '() :accessor recorded-sql)))

(defmethod sql-protocol:execute ((c recording-connection) sql &optional params)
  (push (list sql params) (recorded-sql c))
  (make-instance 'sql-protocol:sql-result))

(deftest alter-table-several-actions
  (let ((stmt (alter-table :t (add-column :a :type :integer) (add-column :b :type :integer))))
    (ok (signals (compile-sql stmt :dialect (make-ansi-dialect)) 'sql-query-error)
        "compile-sql gives one statement or an error")
    (ok (equal '(("ALTER TABLE \"t\" ADD COLUMN \"a\" INTEGER" nil)
                 ("ALTER TABLE \"t\" ADD COLUMN \"b\" INTEGER" nil))
               (compile-sql-statements stmt :dialect (make-ansi-dialect))))
    (ok (equal "ALTER TABLE \"t\" ADD COLUMN \"a\" INTEGER, ADD COLUMN \"b\" INTEGER"
               (compile-sql stmt :dialect (make-instance 'combining-dialect))))
    (ok (equal '(("ALTER TABLE \"t\" ADD COLUMN \"a\" INTEGER" nil))
               (compile-sql-statements (alter-table :t (add-column :a :type :integer))
                                       :dialect (make-ansi-dialect))))
    (ok (= 1 (length (compile-sql-statements (select (from :t))))))))

(deftest alter-type-and-domain-several-actions
  (let ((d (make-ansi-dialect)))
    (ok (equal '("ALTER TYPE \"addr\" ADD ATTRIBUTE \"zip\" CHARACTER VARYING"
                 "ALTER TYPE \"addr\" DROP ATTRIBUTE \"street\"")
               (mapcar #'first
                       (compile-sql-statements
                        (alter-type :addr (add-attribute :zip :text) (drop-attribute :street))
                        :dialect d))))
    (ok (equal '("ALTER DOMAIN \"posint\" SET NOT NULL" "ALTER DOMAIN \"posint\" DROP DEFAULT")
               (mapcar #'first
                       (compile-sql-statements (alter-domain :posint (set-not-null) (drop-default))
                                               :dialect d))))
    (ok (signals (compile-sql (alter-domain :posint (set-not-null) (drop-default)) :dialect d)
                 'sql-query-error))))

(deftest execute-query-runs-each-statement
  (let ((c (make-instance 'recording-connection :driver :recording)))
    (ok (typep (execute-query c (alter-table :t (add-column :a :type :integer)
                                             (add-column :b :type :integer))
                              :dialect (make-ansi-dialect))
               'sql-protocol:sql-result))
    (ok (equal '("ALTER TABLE \"t\" ADD COLUMN \"a\" INTEGER"
                 "ALTER TABLE \"t\" ADD COLUMN \"b\" INTEGER")
               (mapcar #'first (reverse (recorded-sql c)))))
    (ok (notany (lambda (entry) (find #\; (first entry))) (recorded-sql c)))))

;;; Quoting: nothing in an identifier or a value changes the statement.

(defparameter *quoting-vectors*
  (uiop:read-file-form
   (asdf:system-relative-pathname "sql-query" "tests/fixtures/quoting-vectors.sexp"))
  "(:text :ansi-ident :ansi-literal) from SQLAlchemy 2.0 (quoting-vectors.py).")

(deftest hostile-identifiers-stay-quoted
  (ok (<= 10 (length *quoting-vectors*)))
  (dolist (d (list (make-ansi-dialect) (make-instance 'plain-dialect)))
    (dolist (v *quoting-vectors*)
      (let ((q (getf v :ansi-ident)))
        (ok (equal (format nil "SELECT ~a FROM ~a" q q)
                   (%sql (select (columns (col (getf v :text))) (from (getf v :text))) d))
            (format nil "identifier ~s" (getf v :text)))))))

(deftest hostile-values-stay-quoted
  (dolist (v *quoting-vectors*)
    (let ((text (getf v :text)))
      (multiple-value-bind (sql params)
          (compile-sql (select (columns (lit text)) (from :t)
                               (where (:= :a (bindparam :v text))))
                       :dialect (make-ansi-dialect))
        (ok (equal (format nil "SELECT ~a FROM \"t\" WHERE (\"a\" = ?)" (getf v :ansi-literal))
                   sql)
            (format nil "literal ~s" text))
        (ok (equal (list text) params) "bound value goes as a parameter")))))

(deftest nul-is-refused
  (let ((nul (format nil "a~cb" (code-char 0))))
    (ok (signals (%sql (select (from nul))) 'sql-query-error) "identifier")
    (ok (signals (%sql (select (columns (lit nul)))) 'sql-query-error) "string literal")
    (ok (equal (list nul) (%params (select (where (:= :a (bindparam :v nul))))))
        "a bound parameter may hold NUL")))
