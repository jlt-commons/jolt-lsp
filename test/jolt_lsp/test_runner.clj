(ns jolt-lsp.test-runner
  "Run the clojure.test namespaces in this process.

    jolt test

  Exits non-zero on any failure. Spec namespaces are checked by
  jolt-lsp.spec-runner (jolt spec), not here."
  (:require [clojure.test :as t]))

(def test-namespaces
  '[jolt-lsp.smoke-test jolt-lsp.index-test jolt-lsp.analyze-def-test jolt-lsp.extras-test jolt-lsp.refactor-test
    jolt-lsp.syntax-test jolt-lsp.replace-test jolt-lsp.review-test
    jolt-lsp.sdiff.core-test jolt-lsp.sdiff.group-test jolt-lsp.sdiff.names-test
    jolt-lsp.sdiff.address-test jolt-lsp.surgeon.cljc-test jolt-lsp.surgeon.move-test
    jolt-lsp.surgeon.refactor-test jolt-lsp.restructure-test jolt-lsp.dep-source-test
    jolt-lsp.mcp-root-test jolt-lsp.defcfn-proxy-test jolt-lsp.walk-gaps-test
    jolt-lsp.lsp-version-test jolt-lsp.lsp-lifecycle-test jolt-lsp.lsp-client-uri-test
    jolt-lsp.kondo-parity-test jolt-lsp.parinferish-test
    jolt-lsp.mcp-args-test jolt-lsp.paren-doctor-test])

(defn -main [& _args]
  (apply require test-namespaces)
  (let [{:keys [fail error]} (apply t/run-tests test-namespaces)]
    (System/exit (if (zero? (+ (or fail 0) (or error 0))) 0 1))))
