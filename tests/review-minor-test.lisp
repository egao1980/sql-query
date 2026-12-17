(in-package #:sql-query/tests)

;;;; Review 2026-12-17 minor findings (sql-query#29).

;;; Predicates as operands keep their meaning: each one is parenthesised.

(deftest predicates-are-parenthesised-as-operands
  (ok (equal "SELECT * FROM \"t\" WHERE ((\"a\" IS NULL) = (\"b\" IS NULL))"
             (%sql (select (from :t) (where (:= (sql-is-null :a) (sql-is-null :b)))))))
  (ok (equal "SELECT * FROM \"t\" WHERE ((\"x\" BETWEEN 1 AND 2) AND ((\"y\" IS NOT NULL) OR (\"z\" LIKE 'a%')))"
             (%sql (select (from :t)
                           (where (sql-and (sql-between :x 1 2)
                                           (sql-or (sql-is-not-null :y) (sql-like :z "a%"))))))))
  (ok (equal "SELECT * FROM \"t\" WHERE ((\"a\" NOT BETWEEN (\"b\" OR \"c\") AND 2) = TRUE)"
             (%sql (select (from :t)
                           (where (:= (sql-between :a (sql-or :b :c) 2 :not t) t))))))
  (ok (equal "SELECT ((\"a\" IN (1, 2)) = (\"b\" IS DISTINCT FROM \"c\"))"
             (%sql (select (columns (:= (sql-in :a 1 2) (is-distinct-from :b :c)))))))
  (ok (equal "SELECT ((\"a\" SIMILAR TO 'x%') = TRUE)"
             (%sql (select (columns (:= (similar-to :a "x%") t))))))
  (ok (equal "SELECT (\"n\" COLLATE \"C\")"
             (%sql (select (columns (collate :n "C")))))))

;;; Text slots: caller text is quoted or refused, never written raw.

(defparameter *hostile-words*
  (list "x); DROP TABLE t; --" "x' OR '1'='1" "x\" y" "x /* c */" "x -- c" "x;y"
        (format nil "x~cy" (code-char 0)) (format nil "x~%y") ""))

(defmacro refuses (form what)
  `(ok (signals ,form 'sql-query-error) ,what))

(deftest function-name-text-is-checked
  (ok (equal "SELECT my_schema.my_fn(1)" (%sql (select (columns (sql-func "my_schema.my_fn" 1))))))
  (ok (equal "SELECT my_fn(1)" (%sql (select (columns (sql-func :my-fn 1))))))
  (dolist (w *hostile-words*)
    (refuses (%sql (select (columns (sql-func w 1)))) (format nil "function name ~s" w))))

(deftest type-spec-text-is-checked
  (ok (equal "SELECT CAST(\"a\" AS VARCHAR(10))" (%sql (select (columns (sql-cast :a "VARCHAR(10)"))))))
  (ok (equal "SELECT CAST(\"a\" AS TIMESTAMP(3) WITH TIME ZONE)"
             (%sql (select (columns (sql-cast :a "TIMESTAMP(3) WITH TIME ZONE"))))))
  (ok (%has (%sql (select (columns (sql-cast :a '(:varchar 10))))) "VARYING(10)"))
  (dolist (w *hostile-words*)
    (refuses (%sql (select (columns (sql-cast :a w)))) (format nil "type ~s" w)))
  (dolist (spec (list '(:varchar "10); DROP TABLE t; --") '(:char -1) '(:numeric 10 "2) x")
                      '(:varchar 1.5)))
    (refuses (%sql (select (columns (sql-cast :a spec)))) (format nil "type ~s" spec))
    (refuses (%sql (select (columns (sql-cast :a spec))) (make-instance 'plain-dialect))
             (format nil "base dialect type ~s" spec))))

(deftest privilege-text-is-checked
  (ok (equal "GRANT SELECT, UPDATE ON TABLE \"t\" TO \"bob\""
             (%sql (grant '(:select "update") :on :t :to :bob))))
  (dolist (w *hostile-words*)
    (refuses (%sql (grant (list :select w) :on :t :to :bob)) (format nil "privilege ~s" w))
    (refuses (%sql (revoke w :on :t :from :bob)) (format nil "privilege ~s" w))))

(deftest function-language-text-is-checked
  (ok (%has (%sql (create-function :f :returns :integer :language :plpgsql
                                   :body (list (sql-raw "RETURN 1"))))
            "LANGUAGE PLPGSQL"))
  (dolist (w *hostile-words*)
    (refuses (%sql (create-function :f :returns :integer :language w
                                    :body (list (sql-raw "RETURN 1"))))
             (format nil "language ~s" w))))

(deftest lock-table-wait-is-a-count
  (ok (%has (%sql (lock-table :t :wait 5)) "WAIT 5"))
  (dolist (w (list "5; DROP TABLE t" -1 1.5 :forever))
    (refuses (%sql (lock-table :t :wait w)) (format nil "wait ~s" w))))

(deftest collation-locale-is-a-string-literal
  (ok (%has (%sql (create-collation :c :locale "en_US' OR 'x"))
            "LOCALE = 'en_US'' OR ''x'"))
  (ok (%has (%sql (create-collation :c :lc-collate "a'b" :lc-ctype "c'd"))
            "LC_COLLATE = 'a''b', LC_CTYPE = 'c''d'"))
  (ok (%has (%sql (create-collation :c :locale "und" :provider :icu)) "PROVIDER = icu"))
  (refuses (%sql (create-collation :c :locale (format nil "a~cb" (code-char 0)))) "NUL locale")
  (dolist (w *hostile-words*)
    (refuses (%sql (create-collation :c :locale "und" :provider w)) (format nil "provider ~s" w))))

;;; Floats

#+sbcl
(deftest non-finite-float-is-refused
  (refuses (%sql (select (columns (lit sb-ext:double-float-positive-infinity)))) "+inf")
  (refuses (%sql (select (columns (lit sb-ext:single-float-negative-infinity)))) "-inf")
  (ok (equal "SELECT 1.5" (%sql (select (columns (lit 1.5d0)))))))
