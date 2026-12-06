(ns snobol4.recognizers-test
  (:require [clojure.test :refer :all]
            [clojure.java.io :as io]
            [snobol4.core :refer :all]))

; Recognize only: no captures, no actions, match or no match. These mirror the -match and
; -match-fence programs of snobol4ever/corpus, benchmarks/snobol4/demo. The grammars are written
; as EMITTED CODE, the Clojure data the emitter would produce from SNOBOL4 source text. Each runs
; in its own dictionary store, and CHAR is an ordinary Clojure function supplied through GLOBALS.

(defn input [file] (slurp (io/resource (str "snobol4/input/" file))))

(defn recognizer [defs start]
  (GLOBALS (atom {'CHAR (fn [n] (str (char n)))}))
  (doseq [d defs] (EVAL d))
  (EVAL start))

(use-fixtures :each
  (fn [f] (let [old @<GLOBALS>] (try (f) (finally (reset! <GLOBALS> old))))))

;---------------------------------------------------------------------------------------------------
(def claws5-match
  '[(= claws
       [(POS 0)
        (ARBNO
          [(| [(SPAN "0123456789") "_CRD :_PUN"]
              [(NOTANY "_") (BREAK "_") "_" (ANY (& UCASE)) (SPAN ["0123456789" (& UCASE)])])
           (SPAN [" " (CHAR 10)])])
        (RPOS 0)])])

(def claws5-match-fence
  '[(= claws
       [(POS 0)
        (ARBNO
          [(FENCE
             (| [(SPAN "0123456789") "_CRD :_PUN"]
                [(NOTANY "_") (BREAK "_") "_" (ANY (& UCASE)) (SPAN ["0123456789" (& UCASE)])]))
           (SPAN [" " (CHAR 10)])])
        (RPOS 0)])])

(deftest claws5
  (doseq [defs [claws5-match claws5-match-fence]]
    (let [P (recognizer defs 'claws)]
      (is (? (input "claws5.input") P))
      (is (? "1_CRD :_PUN That_CJT the_AT0 " P))
      (is (nil? (? "1_CRD :_PUN That_cjt " P)))
      (is (nil? (? "That_CJT" P))))))

;---------------------------------------------------------------------------------------------------
(def treebank-match
  '[(= delim    (SPAN [" " (CHAR 10)]))
    (= word     [(NOTANY ["( )" (CHAR 10)]) (BREAK ["( )" (CHAR 10)])])
    (= group    ["(" word (ARBNO [delim (| (* group) word)]) ")"])
    (= treebank [(POS 0) (ARBNO [(ARBNO (* group)) delim]) (RPOS 0)])])

(def treebank-match-fence
  '[(= delim    (SPAN [" " (CHAR 10)]))
    (= word     [(NOTANY ["( )" (CHAR 10)]) (BREAK ["( )" (CHAR 10)])])
    (= group    ["(" word (ARBNO [delim (FENCE (| (* group) word))]) ")"])
    (= treebank [(POS 0) (ARBNO [(ARBNO [(* group) FENCE]) delim FENCE]) (RPOS 0)])])

(deftest treebank
  (doseq [defs [treebank-match treebank-match-fence]]
    (let [P (recognizer defs 'treebank)]
      (is (? (input "treebank.input") P))
      (is (? "(S (NP (DT The) (NN cat)))\n" P))
      (is (nil? (? "(S (NP (DT The) (NN cat))\n" P)))
      (is (nil? (? "S (NP cat)\n" P))))))

;---------------------------------------------------------------------------------------------------
(def calculator-1-match
  '[(= I (SPAN "0123456789"))
    (= V (ANY (& LCASE)))
    (= A (| I V ["(" (* X) ")"]))
    (= F (| ["+" (* F)] ["-" (* F)] A))
    (= T (| [F "*" (* T)] [F "/" (* T)] F))
    (= X (| [T "+" (* X)] [T "-" (* X)] T))
    (= C [(POS 0) (ARBNO [X (CHAR 10)]) (RPOS 0)])])

(def calculator-1-match-fence
  '[(= I (SPAN "0123456789"))
    (= V (ANY (& LCASE)))
    (= A (FENCE (| I V ["(" (* X) ")"])))
    (= F (FENCE (| ["+" (* F)] ["-" (* F)] A)))
    (= T (FENCE (| [F "*" (* T)] [F "/" (* T)] F)))
    (= X (FENCE (| [T "+" (* X)] [T "-" (* X)] T)))
    (= C [(POS 0) (ARBNO [X (CHAR 10)]) (RPOS 0)])])

(def calculator-2-match
  '[(= V   (ANY "abcdefghijklmnopqrstuvwxyz"))
    (= I   (SPAN "0123456789"))
    (= A   (| V I ["(" (* X) ")"]))
    (= F   (| A [(ANY "+-") (* F)]))
    (= T   [F (ARBNO [(ANY "*/") F])])
    (= X   [T (ARBNO [(ANY "+-") T])])
    (= eol (CHAR 10))
    (= C   [(POS 0) (ARBNO [X eol]) (RPOS 0)])])

(def calculator-2-match-fence
  '[(= V   (ANY "abcdefghijklmnopqrstuvwxyz"))
    (= I   (SPAN "0123456789"))
    (= A   (FENCE (| V I ["(" (* X) ")"])))
    (= F   (FENCE (| A [(ANY "+-") (* F)])))
    (= T   [F (ARBNO [(ANY "*/") F])])
    (= X   [T (ARBNO [(ANY "+-") T])])
    (= eol (CHAR 10))
    (= C   [(POS 0) (ARBNO [X eol]) (RPOS 0)])])

(defn calculator [defs]
  (let [P (recognizer defs 'C)]
    (is (? (input "calculator.input") P))
    (is (? "1+2*(x-3)\n-y/4\n" P))
    (is (? "" P))
    (is (nil? (? "1+\n" P)))
    (is (nil? (? "(1+2\n" P)))
    (is (nil? (? "1+2" P)))
    (is (nil? (? "A\n" P)))))

(deftest calculator-1          (calculator calculator-1-match))
(deftest calculator-1-fence    (calculator calculator-1-match-fence))
(deftest calculator-2          (calculator calculator-2-match))
(deftest calculator-2-fence    (calculator calculator-2-match-fence))

;---------------------------------------------------------------------------------------------------
(def json-escape
  '[(= jescape
       ["\\"
        (| (ANY "\"/bfnrt\\")
           ["u"
            (ANY "0123456789abcdefABCDEF")
            (ANY "0123456789abcdefABCDEF")
            (ANY "0123456789abcdefABCDEF")
            (ANY "0123456789abcdefABCDEF")])])
    (= jchunk (BREAK ["\"\\" (CHAR 10) (CHAR 13)]))])

(def json-compound
  '[(= jmember [($ " ") jstring ($ " ") ":" (* jelement)])
    (= jobject ["{" (| [jmember (ARBNO [($ " ") "," jmember])] ($ " ")) "}"])
    (= jarray  ["[" (| [(* jelement) (ARBNO [($ " ") "," (* jelement)])] ($ " ")) "]"])])

(def json-match
  (concat
    '[(= ($ " ") (| (SPAN [" " (CHAR 9) (CHAR 10) (CHAR 13)]) ""))]
    json-escape
    '[(= jstring ["\"" jchunk (ARBNO [jescape jchunk]) "\""])
      (= jnumber
         [(| "-" "")
          (| "0" [(ANY "123456789") (| (SPAN "0123456789") "")])
          (| ["." (SPAN "0123456789")] "")
          (| [(ANY "eE") (| (ANY "+-") "") (SPAN "0123456789")] "")])]
    json-compound
    '[(= jvalue   (| jstring jnumber jobject jarray "true" "false" "null"))
      (= jelement [($ " ") (* jvalue) ($ " ")])
      (= json     [(POS 0) jelement (RPOS 0)])]))

(def json-match-fence
  (concat
    '[(= ($ " ") (FENCE (| (SPAN [" " (CHAR 9) (CHAR 10) (CHAR 13)]) "")))]
    json-escape
    '[(= jstring ["\"" jchunk (ARBNO [jescape jchunk]) "\"" FENCE])
      (= jnumber
         [(FENCE (| "-" ""))
          (| "0" [(ANY "123456789") (FENCE (| (SPAN "0123456789") ""))])
          (FENCE (| ["." (SPAN "0123456789")] ""))
          (FENCE (| [(ANY "eE") (FENCE (| (ANY "+-") "")) (SPAN "0123456789")] ""))])]
    json-compound
    '[(= jvalue   (| jstring jnumber [jobject FENCE] [jarray FENCE] "true" "false" "null"))
      (= jelement [($ " ") (* jvalue) ($ " ")])
      (= json     [(POS 0) jelement (RPOS 0)])]))

(deftest json
  (doseq [defs [json-match json-match-fence]]
    (let [P (recognizer defs 'json)]
      (is (? (input "json.input") P))
      (is (? "[1, -2.5e3, \"a\\n\", {\"k\": [true, false, null]}]" P))
      (is (? " {} " P))
      (is (nil? (? "{\"a\":}" P)))
      (is (nil? (? "[1,]" P)))
      (is (nil? (? "01" P)))
      (is (nil? (? "\"unterminated" P))))))
