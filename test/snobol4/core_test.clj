(ns snobol4.core-test
  (:require [clojure.test :refer :all]
            [snobol4.core :refer :all]))

(GLOBALS)

;(use-fixtures :each fixture1 fixture2 ...); :once

(deftest match-1
  (let [ROOT "car"
         PAT '[ROOT (| "s" "es" "")]]
      (is (EVAL '(? "car" PAT)))
      (is (EVAL '(? "cars" PAT)))
      (is (EVAL '(? "cares" PAT)))
  ))

(deftest match-2
  (let [N 1
        P '(| [(EQ N 1) "fox"]
              [(EQ N 2) "wolf"])]
    (is      (EVAL '(? "fox" P)))
    (is (not (EVAL '(? "wolf" P))))))

(deftest match-3
  (let [BD (EVAL '[(POS 0) (| "BE" "BO" "B") (| "AR" "A") (| "DS" "D") (RPOS 0)])]
    (is (? "BEARDS" BD))
    (is (? "BEARD"  BD))
    (is (? "BEADS"  BD))
    (is (? "BEAD"   BD))
    (is (? "BARDS"  BD))
    (is (? "BARD"   BD))
    (is (? "BADS"   BD))
    (is (? "BAD"    BD))
    (is (not (? "BATS"   BD)))))

(deftest match-4
  (let [BR (EVAL '[(POS 0) (| "B" "F" "L" "R") (| "E" "EA") (| "D" "DS") (RPOS 0)])]
    (is (? "BED"    BR))
    (is (? "BEDS"   BR))
    (is (? "BEAD"   BR))
    (is (? "BEADS"  BR))
    (is (? "RED"    BR))
    (is (? "REDS"   BR))
    (is (? "READ"   BR))
    (is (? "READS"  BR))
    (is (? "READS"  BR))
    (is (? "LEAD"   BR))
    (is (not (? "LEADER" BR)))))

(deftest match-5
  (let [A (EVAL '[(POS 0) (ANY "BFLR") (SPAN "EA") "D" (RPOS 0)])]
    (is (? "BED"    A))
    (is (? "FAD"    A))
    (is (? "LEED"   A))
    (is (? "READ"   A))
    (is (? "RAD"    A))
    (is (not (? "IED" A)))
    (is (not (? "JED" A)))
    (is (not (? "BID" A)))))

(deftest match-real
  (def digits "0123456789")
  (def epsilon "")
  (let [real (EVAL (str
         "POS(0)"
        " SPAN(digits)"
        " (  ('.' FENCE(SPAN(digits) | epsilon) | epsilon)"
        "    ('E' | 'e')"
        "    ('+' | '-' | epsilon)"
        "    SPAN(digits)"
        " |  '.' FENCE(SPAN(digits) | epsilon)"
         ")"
        " RPOS(0)"))]
  ; (is (? "1." real))
  ; (is (? "1.6" real))
  ; (is (? "1.61" real))
  ; (is (? "1.6E2" real))
  ; (is (? "1.6e-1" real))
  ; (is (? "1.61e+2" real))
  ; (is (? "1.618e+3" real))
    (is (? "1.618e+10" real))
  ; (is (not (? "1" real)))
  ; (is (not (? "1.6E" real)))
  ; (is (not (? "1.6e" real)))
  ; (is (not (? "1.6E-" real)))
  ; (is (not (? "1.6e-" real)))
  ; (is (not (? "1.6E+" real)))
  ; (is (not (? "1.6e+" real)))
  ))

(deftest match-define
  (def digits "0123456789")
; (def &LCASE "abcdefghijklmnopqrstuvwxyz")
; (def &UCASE "ABCDEFGHIJKLMNOPQRSTUVWXYZ")
  (def epsilon "")
  (let [identifier (EVAL (str
         "POS(0)"
        " ANY(&UCASE &LCASE)"
        " FENCE(SPAN(digits '-.' &UCASE '_' &LCASE) | epsilon)"
        " RPOS(0)"))]
    (is (? "" identifier))
    (is (? "v" identifier))
    (is (? "id" identifier))
    (is (? "ID19" identifier))
    (is (? "match-define" identifier))
    (is (? "v_pat.name" identifier))
  ))

(deftest match-unanchored
  (is (? "BLUEBIRD" "BIRD"))
  (is (nil? (? "BLUEBIRD" "bird")))
  (is (? "THE BLUEBIRD" (EVAL "('GOLD' | 'BLUE') ('FISH' | 'BIRD')")))
  (is (nil? (? "ABC" (EVAL "POS(0) 'B'"))))
  (is (? "" ""))
  (is (nil? (? "" "A"))))

(deftest match-abort
  (let [P (EVAL "ANY('AB') | '1' ABORT")]
    (is (? "-AB-1-" P))
    (is (nil? (? "-1B-A-" P)))))

(deftest match-backtrack
  (is (? "ABCDEF" (EVAL "('A' | 'ABC') ('D' | 'E')")))
  (is (nil? (? "ABCDEF" (EVAL "POS(0) ('A' | 'ABC') ('W' | 'E')"))))
  (is (? "ABX" (EVAL "POS(0) ('A' | 'AB') ('X' | 'Y')"))))

(def deferred_x "VALUE")
(deftest eval-string-and-deferred
  (is (= (EVAL "'a'") "a"))
  (is (= (EVAL "'a' 'b'") "ab"))
  (is (= (EVAL "deferred_x") "VALUE"))
  (is (list? (EVAL "*deferred_x")))
  (is (= (EVAL "*deferred_x") '(identity deferred_x)))
  (is (= (EVAL (EVAL "*deferred_x")) "VALUE"))
  (is (= (EVAL (EVAL "*POS(0)")) '(POS# 0)))
  (is (nil? (EVAL "'unterminated"))))

(deftest predicate-numeric
  (is (= (EQ 1 1) "")) (is (nil? (EQ 1 2)))
  (is (= (NE 1 2) "")) (is (nil? (NE 1 1)))
  (is (= (LT 1 2) "")) (is (nil? (LT 2 2)))
  (is (= (LE 2 2) "")) (is (nil? (LE 3 2)))
  (is (= (GT 2 1) "")) (is (nil? (GT 2 2)))
  (is (= (GE 2 2) "")) (is (nil? (GE 1 2)))
  (is (= (EQ "12" 12) ""))
  (is (= (EQ " 12 " 12.0) ""))
  (is (= (EQ "" 0) ""))
  (is (= (EQ "  " 0) ""))
  (is (= (EQ 0) ""))
  (is (= (LT "1.5" 2) ""))
  (is (= (GT "-1" -2) ""))
  (is (nil? (EQ 9007199254740993 9007199254740992))))

(deftest predicate-not-numeric
  (is (thrown? clojure.lang.ExceptionInfo (EQ "abc" 1)))
  (is (thrown? clojure.lang.ExceptionInfo (NE "abc" 1)))
  (is (thrown? clojure.lang.ExceptionInfo (LT 1 "abc")))
  (is (thrown? clojure.lang.ExceptionInfo (GE "abc")))
  (is (thrown? clojure.lang.ExceptionInfo (EQ [1] 1)))
  (is (thrown? clojure.lang.ExceptionInfo (EVAL "EQ('abc',1)"))))

(deftest additive
  (is (empty? (filter (ns-publics 'clojure.core) (keys (ns-publics 'snobol4.core)))))
  (doseq [S '[= + - * / num < <= > >= not= ==]]
    (is (= (ns-resolve 'clojure.core S) (ns-resolve 'snobol4.core S)) (str S))))

(deftest predicate-lexical
  (is (= (LEQ "a" "a") "")) (is (nil? (LEQ "a" "b")))
  (is (= (LNE "a" "b") "")) (is (nil? (LNE "a" "a")))
  (is (= (LLT "a" "b") "")) (is (nil? (LLT "b" "a")))
  (is (= (LLE "a" "a") "")) (is (nil? (LLE "b" "a")))
  (is (= (LGT "b" "a") "")) (is (nil? (LGT "a" "b")))
  (is (= (LGE "a" "a") "")) (is (nil? (LGE "a" "b")))
  (is (= (LLT "" "a") ""))
  (is (= (LLT "ab" "abc") ""))
  (is (= (LGT "abc" "ab") ""))
  (is (= (LEQ "1" 1) ""))
  (is (nil? (LNE 10 "10")))
  (is (= (LLT 10 9) "")))

(deftest predicate-identity
  (is (= (IDENT "ab" (str "a" "b")) ""))
  (is (nil? (DIFFER "ab" (str "a" "b"))))
  (is (nil? (IDENT "1" 1)))
  (is (= (DIFFER "1" 1) ""))
  (is (= (IDENT 1 1) ""))
  (is (nil? (IDENT 1 1.0)))
  (is (= (IDENT "") ""))
  (is (nil? (IDENT "x")))
  (is (= (DIFFER "x") ""))
  (is (nil? (DIFFER "")))
  (let [P (list 'a)]
    (is (= (IDENT P P) ""))
    (is (nil? (IDENT P (list 'a))))))

(deftest predicate-through-eval
  (doseq [S ["EQ(1,1)" "NE(1,2)" "LT(1,2)" "LE(2,2)" "GT(2,1)" "GE(2,2)" "EQ('12',12)"
             "LEQ('a','a')" "LNE('a','b')" "LLT('a','b')"
             "LLE('a','a')" "LGT('b','a')" "LGE('a','a')"
             "IDENT('a','a')" "DIFFER('a','b')" "IDENT('')" "DIFFER('x')"]]
    (is (= (EVAL S) "") S))
  (doseq [S ["EQ(1,2)" "LT(2,1)" "LLT('b','a')"
             "LGT('a','b')" "IDENT('a','b')" "DIFFER('a','a')"]]
    (is (nil? (EVAL S)) S)))

(defn with-store [G f]
  (let [old @<GLOBALS>]
    (try (f (GLOBALS G)) (finally (reset! <GLOBALS> old)))))

(defn TWICE [x] (str x x))
(def  global_word "BIRD")

(deftest globals-namespace
  (is (= (the-ns 'snobol4.core-test) (GLOBALS 'snobol4.core-test)))
  (binding [*ns* (the-ns 'user)]
    (is (= (EVAL "global_word") "BIRD"))
    (is (= (EVAL "TWICE('ab')") "abab"))
    (is (= (EVAL "global_new = 'x'") "x")))
  (is (= @(ns-resolve 'snobol4.core-test 'global_new) "x"))
  (is (nil? (ns-resolve 'user 'global_new)))
  (is (= (EVAL "global_unset") "")))

(deftest globals-follow-ns
  (with-store nil
    (fn [_]
      (let [N (create-ns 'snobol4.globals-probe)]
        (intern N 'V "here")
        (binding [*ns* N]
          (is (= (EVAL "V") "here"))
          (is (= (EVAL "W = 'y'") "y")))
        (is (= @(ns-resolve N 'W) "y"))
        (is (nil? (ns-resolve 'snobol4.core-test 'W)))
        (remove-ns 'snobol4.globals-probe)))))

(defn check-dictionary [store contents]
  (is (= (EVAL "A") "x"))
  (is (= (EVAL "F(1)") 2))
  (is (= (EVAL "top") "mine"))
  (is (= (EVAL "unset") ""))
  (is (= (EVAL "B = 'y'") "y"))
  (is (= (get (contents store) 'B) "y"))
  (is (= (EVAL "B") "y"))
  (is (nil? (ns-resolve 'snobol4.core-test 'B)))
  (is (= (EVAL "P = 'BI' 'RD'") "BIRD"))
  (is (? "BLUEBIRD" (EVAL "P"))))

(deftest globals-dictionary
  (let [M {'A "x" 'F inc 'top "mine"}]
    (with-store (atom M) #(check-dictionary % deref))
    (with-store M        #(check-dictionary % deref))
    (with-store (java.util.HashMap. M) #(check-dictionary % identity))))

(deftest globals-internal
  (with-store (atom {'LE "mine" 'ARB "mine"})
    (fn [_]
      (is (= (EVAL "LE(1,2)") ""))
      (is (= (EVAL "ARB") ARB))
      (is (= (EVAL "POS(0)") '(POS# 0)))
      (is (string? (EVAL "&LCASE")))
      (is (thrown? clojure.lang.ExceptionInfo (EVAL "ARB = 1")))
      (is (thrown? clojure.lang.ExceptionInfo (EVAL "LLT = 1")))
      (is (thrown? clojure.lang.ExceptionInfo (EVAL "NOPE(1)"))))))

(deftest globals-bad-store
  (let [old @<GLOBALS>]
    (is (thrown? clojure.lang.ExceptionInfo (GLOBALS 12)))
    (is (= old @<GLOBALS>))))

(deftest match-alt-reentry
  (is (? "AB"  (EVAL "POS(0) (('A' 'B') | 'A') 'B' RPOS(0)")))
  (is (? "ABC" (EVAL "POS(0) (('A' | 'AB') | 'X') 'C' RPOS(0)"))))

(deftest match-arbno
  (let [P (EVAL "POS(0) ARBNO('AA' | 'BB' | 'CC') RPOS(0)")]
    (is (? "CCBBAAAACC" P))
    (is (? "" P))
    (is (nil? (? "AABBB" P))))
  (is (? "ABAB" (EVAL "POS(0) ARBNO('A' 'B') RPOS(0)")))
  (is (nil? (? "AB" (EVAL "POS(0) ARBNO('') 'X'")))))

(deftest match-fence-primitive
  (is (nil? (? "1AB+" (EVAL "ANY('AB') FENCE '+'"))))
  (is (? "1AB+" (EVAL "ANY('AB') '+'")))
  (is (nil? (? "ABC" (EVAL "FENCE 'B'"))))
  (is (? "ABC" (EVAL "'A' FENCE 'B'"))))

(deftest match-fence-function
  (is (nil? (? "ABC" (EVAL "POS(0) FENCE('A' | 'AB') 'C'"))))
  (is (? "ABC" (EVAL "POS(0) ('A' | 'AB') 'C'")))
  (is (? "ABBX" (EVAL "POS(0) ('A' | 'AB') FENCE('B' | 'BC') 'X' RPOS(0)")))
  (is (? "XABC" (EVAL "FENCE('A' | 'AB') 'C' | 'X'"))))

(deftest match-deferred
  (with-store (atom {})
    (fn [_]
      (EVAL "ITEM = SPAN('0123456789') | *LIST")
      (EVAL "LIST = '(' ITEM ARBNO(',' ITEM) ')'")
      (EVAL "TEST = POS(0) LIST RPOS(0)")
      (is (? "(12,(3,45,(6)),78)" (EVAL "TEST")))
      (is (nil? (? "(12,(34)" (EVAL "TEST"))))
      (is (nil? (? "(12,,34)" (EVAL "TEST"))))
      (EVAL "GATE = *EQ(N,1) 'FOX' | *EQ(N,2) 'WOLF'")
      (EVAL "N = 2")
      (is (? "WOLF" (EVAL "GATE")))
      (is (nil? (? "FOX" (EVAL "GATE"))))
      (is (nil? (? "xyz" (EVAL "GATE"))))
      (EVAL "N = 1")
      (is (? "FOX" (EVAL "GATE"))))))

(deftest indirect-reference
  (with-store (atom {})
    (fn [S]
      (is (= (EVAL "$' ' = 'x'") "x"))
      (is (= (get @S (symbol " ")) "x"))
      (is (= (EVAL "$' '") "x"))
      (is (= (EVAL "ANIMAL = 'CAT'") "CAT"))
      (is (= (EVAL "CAT = 'MEOW'") "MEOW"))
      (is (= (EVAL "$ANIMAL") "MEOW")))))

(deftest match
  (match-1) (match-2) (match-3) (match-4)
  (match-5) (match-real) (match-define)
  (match-unanchored) (match-abort) (match-backtrack)
  (eval-string-and-deferred)
  (match-alt-reentry) (match-arbno) (match-fence-primitive)
  (match-fence-function) (match-deferred) (indirect-reference)
  (globals-namespace) (globals-follow-ns) (globals-dictionary)
  (globals-internal) (globals-bad-store)
  (additive) (predicate-numeric) (predicate-not-numeric) (predicate-lexical)
  (predicate-identity) (predicate-through-eval))

(defn test-ns-hook [] (match))