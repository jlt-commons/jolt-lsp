(ns jolt-lsp.mcp-args-test
  "A tool call whose arguments do not fit the tool's inputSchema is refused
  before it runs."
  (:require [babashka.fs :as fs]
            [clojure.string :as string]
            [clojure.test :refer [deftest is testing]]
            [jolt-lsp.api :as api]
            [jolt-lsp.mcp :as mcp]))

(def ^:private probe-src
  "(ns probe)\n\n(defn keep-me [] 1)\n\n(defn run [] 2)\n")

(defn- temp-project []
  (let [d (str (fs/canonicalize (fs/create-temp-dir {:prefix "jl-args"})))]
    (spit (str d "/deps.edn") "{:paths [\"src\"]}")
    (fs/create-dirs (str d "/src"))
    (spit (str d "/src/probe.clj") probe-src)
    d))

(defmacro ^:private with-project [[root file] & body]
  `(let [~root (temp-project)
         ~file (str ~root "/src/probe.clj")]
     (try ~@body
          (finally (fs/delete-tree ~root {:force true})))))

(deftest a-misnamed-new-text-does-not-delete-the-form
  (with-project [root file]
    (let [r (mcp/call-tool "jolt_replace_form"
                           {:root root :file file
                            :old_form "(defn run [] 2)"
                            :new_form "(defn run [] 3)"
                            :apply true})]
      (is (false? (:ok r)) (pr-str r))
      (is (= ["new_text"] (:missing r)))
      (is (= ["new_form"] (:unknown r)))
      (is (string/includes? (:error r) "new_text"))
      (is (string/includes? (:error r) "new_form"))
      (is (= probe-src (slurp file)) "the file is untouched"))))

(deftest an-explicit-empty-new-text-still-deletes
  (with-project [root file]
    (let [r (mcp/call-tool "jolt_replace_form"
                           {:root root :file file
                            :old_form "(defn run [] 2)" :new_text "" :apply true})]
      (is (:ok r) (pr-str r))
      (is (not (string/includes? (slurp file) "defn run")))
      (is (string/includes? (slurp file) "defn keep-me")))))

(deftest replace-form-refuses-an-absent-new-text
  (with-project [root file]
    (let [r (api/replace-form* root {:file file :old-form "(defn run [] 2)" :apply true})]
      (is (false? (:ok r)) (pr-str r))
      (is (string/includes? (:reason r) "new_text"))
      (is (= probe-src (slurp file))))))

(deftest arguments-are-checked-against-the-schema
  (with-project [root file]
    (testing "a required argument that is absent or null"
      (let [r (mcp/call-tool "jolt_symbols" {:root root})]
        (is (false? (:ok r)))
        (is (= ["file"] (:missing r))))
      (let [r (mcp/call-tool "jolt_symbols" {:root root :file nil})]
        (is (= ["file"] (:missing r)))))
    (testing "a key the schema does not declare"
      (let [r (mcp/call-tool "jolt_replace_form"
                             {:root root :file file :old_form "(defn run [] 2)"
                              :new_text "(defn run [] 3)" :aply true})]
        (is (false? (:ok r)))
        (is (= ["aply"] (:unknown r)))
        (is (string/includes? (:error r) "apply") "the accepted names are listed")
        (is (= probe-src (slurp file)))))
    (testing "string keys and dashed spellings are the same arguments"
      (let [r (mcp/call-tool "jolt_replace_form"
                             {"root" root "file" file "old-form" "(defn run [] 2)"
                              "new-text" "(defn run [] 3)"})]
        (is (:ok r) (pr-str r))))
    (testing "an unknown tool is still reported as one"
      (is (string/includes? (:error (mcp/call-tool "jolt_nope" {:root root}))
                            "unknown tool")))))

(deftest replace-form-takes-a-range-from-jolt-form
  (with-project [root file]
    (let [forms (mcp/call-tool "jolt_form" {:root root :file file :mode "top"})
          run (some #(when (string/includes? (:text %) "defn run") %)
                    (if (map? forms) (:forms forms) forms))
          r (mcp/call-tool "jolt_replace_form"
                           {:root root :file file :range (:range run)
                            :new_text "(defn run [] 3)" :apply true})]
      (is (= [5 1 5 16] (:range run)) (pr-str forms))
      (is (:ok r) (pr-str r))
      (is (= (string/replace probe-src "2" "3") (slurp file))))
    (testing "neither old_form nor range"
      (let [r (mcp/call-tool "jolt_replace_form" {:root root :file file :new_text "x"})]
        (is (false? (:ok r)))
        (is (= "pass old_form or range" (:reason r)))))))

(deftest a-refused-call-is-an-mcp-error
  (with-project [root file]
    (let [resp (mcp/handle {:jsonrpc "2.0" :id 1 :method "tools/call"
                            :params {:name "jolt_replace_form"
                                     :arguments {:root root :file file
                                                 :old_form "(defn run [] 2)"
                                                 :new_form "(defn run [] 3)"
                                                 :apply true}}})]
      (is (true? (get-in resp [:result :isError])))
      (is (string/includes? (get-in resp [:result :content 0 :text]) "new_text"))
      (is (= probe-src (slurp file))))))

(deftest a-batch-op-is-checked-like-a-call
  (with-project [root file]
    (let [r (mcp/call-tool "jolt_batch"
                           {:root root
                            :ops [{:tool "jolt_symbols" :args {:file file}}
                                  {:tool "jolt_symbols" :args {:fle file}}]})
          [good bad] (:results r)]
      (is (not (false? (:ok good))) (pr-str good))
      (is (false? (:ok bad)))
      (is (= ["file"] (:missing bad)))
      (is (= ["fle"] (:unknown bad))))))
