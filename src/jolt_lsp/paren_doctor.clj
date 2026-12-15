;; Adapted from xificurC's paren-doctor.py:
;; https://gist.github.com/xificurC/85085ab642abff13396334491adfb9f1
(ns jolt-lsp.paren-doctor
  "Fail-fast Clojure delimiter and reader-form validation."
  (:require [clojure.string :as str]))

(def ^:private opener->closer {\( \) \[ \] \{ \}})
(def ^:private closer->opener {\) \( \] \[ \} \{})

(def ^:private reader-whitespace
  #{\space \tab \return \newline \formfeed \backspace \,})

(def ^:private token-terminators
  #{\space \tab \return \newline \formfeed \backspace \,
    \( \) \[ \] \{ \} \" \; \\})

(def ^:private form-prefixes #{\' \` \~ \@ \^})

(defn- char-at [s i]
  (when (< i (count s))
    (nth s i)))

(defn- advance [s p n]
  (loop [left n i (:i p) line (:line p) col (:col p)]
    (if (pos? left)
      (if (>= i (count s))
        {:i i :line line :col col}
        (if (= \newline (nth s i))
          (recur (dec left) (inc i) (inc line) 1)
          (recur (dec left) (inc i) line (inc col))))
      {:i i :line line :col col})))

(defn- skip-line [s p]
  (let [i (:i p)
        end (or (str/index-of s "\n" i) (count s))]
    (advance s p (- end i))))

(defn- scan-string [s p kind]
  (let [start p
        p (advance s p 1)]
    (loop [left (count s) p p]
      (if (pos? left)
        (cond
          (>= (:i p) (count s))
          [{:kind :unclosed-string :string-kind kind
            :line (:line start) :col (:col start)} p]

          (= \\ (char-at s (:i p)))
          (recur (dec left) (advance s p 2))

          (= \" (char-at s (:i p)))
          [nil (advance s p 1)]

          :else
          (recur (dec left) (advance s p 1)))
        [{:kind :unclosed-string :string-kind kind
          :line (:line start) :col (:col start)} p]))))

(defn- alnum? [c]
  (when c
    (let [n (int c)]
      (or (<= (int \a) n (int \z))
          (<= (int \A) n (int \Z))
          (<= (int \0) n (int \9))))))

(defn- skip-char [s p]
  (let [p (advance s p 1)
        c (char-at s (:i p))]
    (cond
      (nil? c) p
      (alnum? c)
      (loop [left (count s) p p]
        (if (and (pos? left) (alnum? (char-at s (:i p))))
          (recur (dec left) (advance s p 1))
          p))
      :else (advance s p 1))))

(defn- skip-token [s p]
  (loop [left (count s) p p]
    (let [c (char-at s (:i p))]
      (if (or (not (pos? left)) (nil? c) (contains? token-terminators c))
        p
        (recur (dec left) (advance s p 1))))))

(defn- skip-atom
  "Past one whole token, so a quote or # inside a symbol (x', foo#) is not
  taken for a reader prefix. A prefix or whitespace is one character."
  [s p]
  (let [c (char-at s (:i p))]
    (if (or (= \# c) (contains? form-prefixes c) (contains? token-terminators c))
      (advance s p 1)
      (skip-token s p))))

(defn- skip-form [s p]
  (loop [left (inc (count s)) p p stack [] targets [0]]
    (if-not (pos? left)
      (when-let [{:keys [opener line col]} (peek stack)]
        [{:kind :missing :opener opener :closer (get opener->closer opener)
          :line line :col col} p])
      (let [c (char-at s (:i p))
            target (peek targets)]
        (cond
          (nil? c)
          (if-let [{:keys [opener line col]} (peek stack)]
            [{:kind :missing :opener opener :closer (get opener->closer opener)
              :line line :col col} p]
            [nil p])

          (contains? reader-whitespace c)
          (recur (dec left) (advance s p 1) stack targets)

          (= \; c)
          (recur (dec left) (skip-line s p) stack targets)

          (and (= \# c) (= \! (char-at s (inc (:i p)))))
          (recur (dec left) (skip-line s (advance s p 2)) stack targets)

          (= \" c)
          (let [[err p'] (scan-string s p :string)]
            (if err
              [err p']
              (let [targets' (if (= (count stack) target) (pop targets) targets)]
                (if (empty? targets')
                  [nil p']
                  (recur (dec left) p' stack targets')))))

          (= \\ c)
          (let [p' (skip-char s p)
                targets' (if (= (count stack) target) (pop targets) targets)]
            (if (empty? targets')
              [nil p']
              (recur (dec left) p' stack targets')))

          (and (= \# c) (= \" (char-at s (inc (:i p)))))
          (let [[err p'] (scan-string s (advance s p 1) :regex)]
            (if err
              [err p']
              (let [targets' (if (= (count stack) target) (pop targets) targets)]
                (if (empty? targets')
                  [nil p']
                  (recur (dec left) p' stack targets')))))

          (and (= \# c) (= \_ (char-at s (inc (:i p)))))
          (recur (dec left) (advance s p 2) stack
                 (conj targets (count stack)))

          (and (= \# c) (= \^ (char-at s (inc (:i p)))))
          (recur (dec left) (advance s p 2) stack
                 (conj targets (count stack)))

          (and (= \# c) (contains? #{\' \=} (char-at s (inc (:i p)))))
          (recur (dec left) (advance s p 2) stack targets)

          ;; ##Inf, ##NaN: the token is the form, not a prefix of the next one
          (and (= \# c) (= \# (char-at s (inc (:i p)))))
          (let [p' (skip-token s (advance s p 2))
                targets' (if (= (count stack) target) (pop targets) targets)]
            (if (empty? targets')
              [nil p']
              (recur (dec left) p' stack targets')))

          (= \# c)
          (recur (dec left) (skip-token s (advance s p 1)) stack targets)

          (= \^ c)
          (recur (dec left) (advance s p 1) stack
                 (conj targets (count stack)))

          (contains? form-prefixes c)
          (recur (dec left)
                 (advance s p (if (and (= \~ c)
                                       (= \@ (char-at s (inc (:i p)))))
                                2 1))
                 stack targets)

          (get opener->closer c)
          (recur (dec left) (advance s p 1)
                 (conj stack {:opener c :line (:line p) :col (:col p)})
                 targets)

          (get closer->opener c)
          (if-let [{:keys [opener line col]} (peek stack)]
            (if (= opener (get closer->opener c))
              (let [stack' (pop stack)
                    p' (advance s p 1)
                    targets' (if (= (count stack') target) (pop targets) targets)]
                (if (empty? targets')
                  [nil p']
                  (recur (dec left) p' stack' targets')))
              [{:kind :mismatched :expected (get opener->closer opener) :got c
                :open-line line :open-col col
                :line (:line p) :col (:col p)} p])
            [{:kind :extra :char c :line (:line p) :col (:col p)} p])

          :else
          (let [p' (skip-token s p)
                targets' (if (= (count stack) target) (pop targets) targets)]
            (if (empty? targets')
              [nil p']
              (recur (dec left) p' stack targets'))))))))

(defn structural-check
  "The first delimiter or string problem in `s`, or nil."
  [s]
  (loop [left (inc (count s))
         p {:i 0 :line 1 :col 1} stack []]
    (if-not (pos? left)
      (when-let [{:keys [opener line col]} (peek stack)]
        {:kind :missing :opener opener :closer (get opener->closer opener)
         :line line :col col})
      (if (>= (:i p) (count s))
        (when-let [{:keys [opener line col]} (peek stack)]
          {:kind :missing :opener opener :closer (get opener->closer opener)
           :line line :col col})
        (let [c (char-at s (:i p))]
          (cond
            (= \; c)
            (recur (dec left) (skip-line s p) stack)

            (= \" c)
            (let [[err p'] (scan-string s p :string)]
              (if err err (recur (dec left) p' stack)))

            (= \\ c)
            (recur (dec left) (skip-char s p) stack)

            (and (= \# c) (= \" (char-at s (inc (:i p)))))
            (let [[err p'] (scan-string s (advance s p 1) :regex)]
              (if err err (recur (dec left) p' stack)))

            (and (= \# c) (= \_ (char-at s (inc (:i p)))))
            (let [[err p'] (skip-form s (advance s p 2))]
              (if err err (recur (dec left) p' stack)))

            (and (= \# c) (= \! (char-at s (inc (:i p)))))
            (recur (dec left) (skip-line s (advance s p 2)) stack)

            (get opener->closer c)
            (recur (dec left) (advance s p 1)
                   (conj stack {:opener c :line (:line p) :col (:col p)}))

            (get closer->opener c)
            (if-let [{:keys [opener line col]} (peek stack)]
              (if (= opener (get closer->opener c))
                (recur (dec left) (advance s p 1) (pop stack))
                {:kind :mismatched :expected (get opener->closer opener) :got c
                 :open-line line :open-col col
                 :line (:line p) :col (:col p)})
              {:kind :extra :char c :line (:line p) :col (:col p)})

            :else
            (recur (dec left) (skip-atom s p) stack)))))))

(def ^:private defining-heads
  #{"def" "defn" "defn-" "defmacro" "defmacro-" "defmulti" "defmethod"
    "defprotocol" "defrecord" "deftype" "defstruct" "defonce" "declare"
    "definterface" "definline" "defalias"})

(def ^:private head-punctuation #{\- \* \_ \+ \/ \. \! \? \< \>})

(defn- head-char? [c]
  (or (alnum? c) (contains? head-punctuation c)))

(defn- read-head [s i]
  (loop [left (inc (count s)) i i]
    (when (pos? left)
      (let [c (char-at s i)]
        (cond
          (nil? c) nil
          (contains? reader-whitespace c)
          (recur (dec left) (inc i))
          (= \; c)
          (recur (dec left)
                 (or (some-> (str/index-of s "\n" i) inc) (count s)))
          (contains? #{\' \` \,} c)
          (recur (dec left) (inc i))
          (head-char? c)
          (loop [left (inc (count s)) end i]
            (if (and (pos? left) (head-char? (char-at s end)))
              (recur (dec left) (inc end))
              (subs s i end)))
          :else nil)))))

(defn subsumption-check
  "The first unquoted defining form nested in another one, or nil. Such code
  is legal Clojure; it is a hint that a closer went missing, not an error.
  `s` must be structurally sound."
  [s]
  (loop [left (inc (count s)) p {:i 0 :line 1 :col 1}
         stack [] pending nil]
    (when (pos? left)
      (let [c (char-at s (:i p))
            context (if (nil? pending)
                      (if-let [parent (peek stack)] (:quote-context parent) nil)
                      pending)]
        (cond
          (nil? c) nil

          (contains? reader-whitespace c)
          (recur (dec left) (advance s p 1) stack pending)

          (= \; c)
          (recur (dec left) (skip-line s p) stack pending)

          (= \" c)
          (let [[_ p'] (scan-string s p :string)]
            (recur (dec left) p' stack nil))

          (= \\ c)
          (recur (dec left) (skip-char s p) stack nil)

          (and (= \# c) (= \" (char-at s (inc (:i p)))))
          (let [[_ p'] (scan-string s (advance s p 1) :regex)]
            (recur (dec left) p' stack nil))

          (and (= \# c) (= \_ (char-at s (inc (:i p)))))
          (let [[_ p'] (skip-form s (advance s p 2))]
            (recur (dec left) p' stack pending))

          (and (= \# c) (= \! (char-at s (inc (:i p)))))
          (recur (dec left) (skip-line s (advance s p 2)) stack pending)

          (= \^ c)
          (let [[_ p'] (skip-form s (advance s p 1))]
            (recur (dec left) p' stack pending))

          (and (= \# c) (= \^ (char-at s (inc (:i p)))))
          (let [[_ p'] (skip-form s (advance s p 2))]
            (recur (dec left) p' stack pending))

          (and (= \# c) (= \' (char-at s (inc (:i p)))))
          (recur (dec left) (advance s p 2) stack :quote)

          (= \# c)
          (recur (dec left) (skip-token s (advance s p 1)) stack pending)

          (= \' c)
          (recur (dec left) (advance s p 1) stack :quote)

          (= \` c)
          (recur (dec left) (advance s p 1) stack :syntax-quote)

          (= \~ c)
          (recur (dec left)
                 (advance s p (if (= \@ (char-at s (inc (:i p)))) 2 1))
                 stack (if (= :quote context) :quote :unquote))

          (get opener->closer c)
          (let [head (when (= \( c) (read-head s (inc (:i p))))
                quoted (contains? #{:quote :syntax-quote} context)
                parent (when (and (= \( c)
                                  (contains? defining-heads head)
                                  (not quoted))
                         (some (fn [frame]
                                 (when (and (contains? defining-heads (:head frame))
                                            (not (:quoted frame)))
                                   frame))
                               (reverse stack)))]
            (if parent
              {:kind :subsumed-def :form head :line (:line p) :col (:col p)
               :enclosing-form (:head parent)
               :enclosing-line (:line parent) :enclosing-col (:col parent)}
              (recur (dec left) (advance s p 1)
                     (conj stack {:opener c :head head :quoted quoted
                                  :quote-context context
                                  :line (:line p) :col (:col p)})
                     nil)))

          (get closer->opener c)
          (recur (dec left) (advance s p 1)
                 (if (seq stack) (pop stack) stack) nil)

          :else
          (recur (dec left) (skip-atom s p) stack nil))))))

(defn check
  "Return the first structural or subsumption finding in Clojure source."
  [s]
  (let [s (str s)]
    (or (structural-check s)
        (subsumption-check s))))
