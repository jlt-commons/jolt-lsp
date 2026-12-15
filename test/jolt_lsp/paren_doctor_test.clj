(ns jolt-lsp.paren-doctor-test
  (:require [clojure.test :refer [deftest is]]
            [jolt-lsp.paren-doctor :as doctor]))

(deftest clean-source-and-reader-forms-pass
  (doseq [s [""
             "(ns demo)\n(defn f [] 1)"
             "(list #(inc %) #'foo #?@(:jolt [1] :default [2]) #:a{:x 1} #inst \"2026-01-01\")"]]
    (is (nil? (doctor/check s)) (pr-str s))))

(deftest an-extra-closer-fails-fast
  (is (= {:kind :extra :char \) :line 1 :col 14}
         (doctor/check "(defn f [] 1))")))
  (is (= {:kind :extra :char \) :line 1 :col 14}
         (doctor/check "(defn a [] 1)) (defn b []"))
      "the later missing closer must not hide the earlier extra closer"))

(deftest a-mismatched-closer-names-both-ends
  (is (= {:kind :mismatched
          :expected \] :got \)
          :open-line 1 :open-col 1
          :line 1 :col 2}
         (doctor/check "[)"))))

(deftest a-missing-closer-names-the-deepest-unclosed-opener
  (is (= {:kind :missing :opener \( :closer \) :line 1 :col 1}
         (doctor/check "(defn f [x]")))
  (is (= {:kind :missing :opener \{ :closer \} :line 1 :col 2}
         (doctor/check "#{1 2"))))

(deftest an-unclosed-string-or-regex-names-its-opening-quote
  (is (= {:kind :unclosed-string :string-kind :string :line 1 :col 1}
         (doctor/check "\"abc")))
  (is (= {:kind :unclosed-string :string-kind :regex :line 1 :col 2}
         (doctor/check "#\"abc"))))

(deftest delimiters-in-literals-and-comments-do-not-count
  (doseq [s ["(def s \"a)b\") ; ] }\n(def r #\"[)]\")\n(def c \\))\n(def n \\newline)"
             "(def s \"a\\\"b)c\")"
             "#!/usr/bin/env jolt\n(println \")\") ; comment ]"]]
    (is (nil? (doctor/check s)) (pr-str s))))

(deftest discarded-forms-have-their-own-balanced-structure
  (is (= {:kind :missing :opener \[ :closer \] :line 1 :col 4}
         (doctor/check "#_ [1 2")))
  (is (nil? (doctor/check "(defn f [] 1) #_ [1 2] (defn g [] 2)"))))

(deftest malformed-dispatch-never-throws
  (doseq [s ["#" "#?" "#?@" "#:" "#'" "#_" "#=" "#^"]]
    (is (try
          (let [r (doctor/check s)]
            (or (nil? r) (map? r)))
          (catch Throwable _ false))
        (pr-str s))))

(deftest crlf-does-not-shift-the-next-lines-column
  (is (= {:kind :extra :char \) :line 2 :col 1}
         (doctor/check "(def a 1)\r\n)"))))

(deftest an-unquoted-nested-definition-is-subsumed
  (is (= {:kind :subsumed-def
          :form "defn" :line 2 :col 3
          :enclosing-form "defn" :enclosing-line 1 :enclosing-col 1}
         (doctor/check "(defn outer []\n  (defn inner [] 1))"))))

(deftest every-reference-defining-head-is-recognized
  (doseq [head ["def" "defn" "defn-" "defmacro" "defmacro-" "defmulti"
                "defmethod" "defprotocol" "defrecord" "deftype" "defstruct"
                "defonce" "declare" "definterface" "definline" "defalias"]]
    (let [finding (doctor/check (str "(defn outer [] (" head " inner 1))"))]
      (is (= :subsumed-def (:kind finding)) head)
      (is (= head (:form finding)) head))))

(deftest subsumption-crosses-non-defining-wrappers
  (is (= :subsumed-def
         (:kind (doctor/check "(defn outer [] (when true (defn inner [] 1)))"))))
  (is (nil? (doctor/check "(when true (defn inner [] 1))"))))

(deftest quoted-generated-definitions-are-exempt
  (doseq [s ["(defn outer [] '(defn inner [] 1))"
             "(defn outer [] ' (defn inner [] 1))"
             "(defmacro outer [] `(defn inner [] 1))"]]
    (is (nil? (doctor/check s)) (pr-str s))))

(deftest unquoted-definitions-are-code
  (doseq [s ["(defmacro outer [] `(do ~(defn inner [] 1)))"
             "(defmacro outer [] `(do ~@(defn inner [] 1)))"]]
    (is (= :subsumed-def (:kind (doctor/check s))) (pr-str s))))

(deftest discarded-definitions-do-not-subsume
  (is (nil? (doctor/check "(defn outer [] #_(defn inner [] 1))")))
  (is (= {:kind :subsumed-def
          :form "defn" :line 1 :col 38
          :enclosing-form "defn" :enclosing-line 1 :enclosing-col 1}
         (doctor/check "(defn outer [] #_(defn ignored [] 1) (defn inner [] 1))"))))

(deftest structural-failure-wins-over-subsumption
  (is (= :extra (:kind (doctor/check "(defn outer [] (defn inner [] 1)))")))))

(deftest quote-state-survives-reader-prefixes
  (doseq [s ["(defn outer [] '^:private (defn inner [] 1))"
             "(defn outer [] '#(defn inner []))"
             "(defn outer [] '#?(:jolt (defn inner [] 1)))"
             "(defn outer [] '#_foo (defn inner [] 1))"
             "(defn outer [] '~(defn inner [] 1))"]]
    (is (nil? (doctor/check s)) (pr-str s))))

(deftest unquote-state-survives-reader-prefixes
  (doseq [s ["(defmacro outer [] `(do ~^:private (defn inner [] 1)))"
             "(defmacro outer [] `(do ~#?(:jolt (defn inner [] 1))))"
             "(defmacro outer [] `(do ~#_foo (defn inner [] 1)))"]]
    (is (= :subsumed-def (:kind (doctor/check s))) (pr-str s))))

(deftest discard-skips-metadata-and-comma-prefixed-forms
  (doseq [s ["(defn outer [] #_ ^:private (defn inner [] 1))"
             "(defn outer [] #_ #^:private (defn inner [] 1))"
             "(defn outer [] #_ ,(defn inner [] 1))"]]
    (is (nil? (doctor/check s)) (pr-str s))))

(deftest stacked-discards-drop-one-form-each
  (is (nil? (doctor/check "(defn outer [] #_ #_ (defn a []) (defn b []) 1)")))
  (is (= :subsumed-def
         (:kind (doctor/check "(defn outer [] #_ #_ (defn a []) (defn b []) (defn c []))")))))

(deftest symbolic-values-are-whole-forms
  (doseq [s ["[1 #_ ##Inf]" "[#_##NaN 1]"]]
    (is (nil? (doctor/check s)) (pr-str s)))
  (is (= :subsumed-def (:kind (doctor/check "(defn outer [] #_ ##Inf (defn inner []))")))))

(deftest reader-characters-inside-symbols-are-not-prefixes
  (is (nil? (doctor/check "[foo#_]")))
  (doseq [s ["(defn outer [x x'] (defn inner []))"
             "(defn outer [] (f x') (defn inner []))"]]
    (is (= :subsumed-def (:kind (doctor/check s))) (pr-str s))))
