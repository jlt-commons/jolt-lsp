(ns jolt-lsp.spec.paren-doctor-spec
  "Fail-fast Clojure delimiter and reader-form validation."
  (:require [writ.spec :refer [spec ann graph law]]))

(spec jolt-lsp.paren-doctor {:require :tested})

(ann check [String -> (Opt (Map Any Any))])
(ann structural-check [String -> (Opt (Map Any Any))])
(ann subsumption-check [String -> (Opt (Map Any Any))])

(graph validation
  {:start :source
   :states {:source String
            :finding (Opt (Map Any Any))}
   :edges {:source {[check] #{:finding}}}
   :final [:finding]})

(law check-is-total
  (forall [s String]
    (or (nil? (check s)) (map? (check s)))))

(law empty-is-clean
  (nil? (check "")))

(law ordinary-source-is-clean
  (nil? (check "(ns demo)\n(defn f [] 1)")))

(law extra-closer-is-found
  (= :extra (:kind (check "(defn f [] 1))"))))

(law mismatched-closer-is-found
  (= :mismatched (:kind (check "[)"))))

(law missing-closer-is-found
  (= :missing (:kind (check "(defn f [x]"))))

(law unclosed-string-is-found
  (= :unclosed-string (:kind (check "\"abc"))))

(law reader-forms-are-clean
  (nil? (check "(list #(inc %) #'foo #?@(:jolt [1] :default [2]) #:a{:x 1} #inst \"2026-01-01\")")))

(law nested-definition-is-subsumed
  (= :subsumed-def (:kind (check "(defn outer [] (defn inner [] 1))"))))

(law quoted-definition-is-exempt
  (nil? (check "(defn outer [] '(defn inner [] 1))")))

(law discarded-definition-is-exempt
  (nil? (check "(defn outer [] #_(defn inner [] 1))")))

(law nesting-is-not-a-structural-problem
  (nil? (structural-check "(defn outer [] (defn inner [] 1))")))

(law structural-check-finds-an-extra-closer
  (= :extra (:kind (structural-check "(defn f [] 1))"))))

(law subsumption-check-finds-nesting
  (= :subsumed-def (:kind (subsumption-check "(defn outer [] (defn inner [] 1))"))))

(law siblings-are-not-nested
  (nil? (subsumption-check "(defn a [] 1) (defn b [] 2)")))

(law stacked-discards-drop-one-form-each
  (nil? (check "(defn outer [] #_ #_ (defn a []) (defn b []) 1)")))
