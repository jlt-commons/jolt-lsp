(ns jolt-lsp.spec.paren-doctor-spec
  "Fail-fast Clojure delimiter and reader-form validation."
  (:require [writ.spec :refer [spec ann graph law]]))

(spec jolt-lsp.paren-doctor {:require :tested})

(ann check [String -> (Opt (Map Any Any))])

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
