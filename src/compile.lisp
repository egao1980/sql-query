(in-package #:sql-query)

(defun %default-dialect ()
  (or *sql-dialect*
      (gethash :ansi *sql-dialect-registry*)
      (make-ansi-dialect)))

(defun %split-actions (statement actions make-part)
  (if (rest actions)
      (mapcar make-part actions)
      (list statement)))

(defmethod statement-parts (dialect (stmt alter-table-statement))
  (if (dialect-combines-alter-actions-p dialect)
      (list stmt)
      (%split-actions stmt (alter-table-actions stmt)
                      (lambda (a)
                        (make-instance 'alter-table-statement
                                       :table (alter-table-table stmt)
                                       :actions (list a))))))

(defmethod statement-parts (dialect (stmt alter-type-statement))
  (declare (ignore dialect))
  (%split-actions stmt (alter-type-actions stmt)
                  (lambda (a)
                    (make-instance 'alter-type-statement
                                   :name (alter-type-name stmt) :actions (list a)))))

(defmethod statement-parts (dialect (stmt alter-domain-statement))
  (declare (ignore dialect))
  (%split-actions stmt (alter-domain-actions stmt)
                  (lambda (a)
                    (make-instance 'alter-domain-statement
                                   :name (alter-domain-name stmt) :actions (list a)))))

(defun %compile-one (statement dialect)
  (let* ((ctx (make-instance 'emit-context :dialect dialect))
         (sql (with-output-to-string (s)
                (emit-sql dialect statement s ctx))))
    (values sql (coerce (emit-context-params ctx) 'list))))

(defun compile-sql (statement &key (dialect nil dialect-p))
  "Compile STATEMENT to SQL string + params list for DIALECT.
   Returns (values sql-string params-list).
   Default dialect is ANSI (`*sql-dialect*` / :ansi registry).
   A STATEMENT that runs as several statements on DIALECT (an ALTER with
   several actions, see STATEMENT-PARTS) signals SQL-QUERY-ERROR: use
   COMPILE-SQL-STATEMENTS or EXECUTE-QUERY."
  (check-type statement sql-node)
  (let* ((d (if dialect-p dialect (%default-dialect)))
         (parts (statement-parts d statement)))
    (when (rest parts)
      (%err "~a runs as ~d statements on ~a: use compile-sql-statements or execute-query"
            (class-name (class-of statement)) (length parts) (class-name (class-of d))))
    (%compile-one (first parts) d)))

(defun compile-sql-statements (statement &key (dialect nil dialect-p))
  "Compile STATEMENT for DIALECT to a list of (sql-string params-list), one per
   statement it runs as (STATEMENT-PARTS): an ALTER with several actions is
   several statements where the dialect has no comma form. Never joins
   statements with `;` in one string."
  (check-type statement sql-node)
  (let ((d (if dialect-p dialect (%default-dialect))))
    (mapcar (lambda (part) (multiple-value-list (%compile-one part d)))
            (statement-parts d statement))))
