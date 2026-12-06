(ns snobol4.core
  (:gen-class)
  (:require [clojure.zip :as z :refer [zipper root node down up right left branch? rightmost leftmost]])
  (:require [clojure.edn :as edn])
  (:require [clojure.pprint :as pp])
  (:require [clojure.java.io :as io])
; (:require [clojure.core.matrix :refer :all])
; (:require [clojure.core.matrix.operators :refer :all])
  (:require [instaparse.core :as insta :refer [defparser]]); :refer-macros [defparser]]); ClojureScript
)
;---------------------------------------------------------------------------------------------------
(defn Σ+        ([x y] (clojure.core/+ x y)) ([x] (clojure.core/+ x)))
(defn subtract  ([x y] (clojure.core/- x y)) ([x] (clojure.core/- x)))
(defn multiply  ([x y] (clojure.core/* x y)) ([x] (clojure.core/* x)))
(defn divide     [x y] (clojure.core// x y))
(defn equal      [x y] (clojure.core/= x y))
(defn not-equal  [x y] (clojure.core/not= x y))
(defn out       [item] (binding [pp/*print-right-margin* 120, pp/*print-miser-width* 100] (pp/pprint item)) item)
;---------------------------------------------------------------------------------------------------
(declare EVAL!)
(declare INVOKE)
(declare MATCH)
(def grammar
"<expr>     ::=  <__> asn <__>
  asn       ::=  mch | mch  <_  '='  _>  asn
  mch       ::=  and | and  <_  '?'  _>  and (<_ '=' _> and)?
  and       ::=  alt | and  <_  '&'  _>  alt
  alt       ::=  cat | cat (<_  '|'  _>  cat)+
  cat       ::=  at  | at  (<_>          at)+
  at        ::=  sum | at   <_  '@'  _>  sum
  sum       ::=  hsh | sum  <_> '+' <_>  hsh
                     | sum  <_> '-' <_>  hsh
  hsh       ::=  div | hsh  <_  '#'  _>  div
  div       ::=  mul | div  <_  '/'  _>  mul
  mul       ::=  pct | mul  <_  '*'  _>  pct
  pct       ::=  xp  | pct  <_  '%'  _>  xp
  xp        ::=  cap | cap  <_> '^' <_>  xp
                     | cap  <_> '!' <_>  xp
                     | cap  <_> '**' <_> xp
  cap       ::=  ttl | ttl  <_> '$' <_>  cap
                     | ttl  <_> '.' <_>  cap
  ttl       ::=  uop | ttl  <_  '~'  _>  uop
  uop       ::=  ndx | '@' uop | '~' uop | '?' uop | '&' uop | '+' uop
                     | '-' uop | '*' uop | '$' uop | '.' uop | '!' uop
                     | '%' uop | '/' uop | '#' uop | '=' uop | '|' uop
  ndx       ::=  itm | ndx <'<'> lst <'>'> | ndx <'['> lst <']'>
  <itm>     ::=  I | R | S | N | grp | cnd | inv
  <grp>     ::=  <'('> expr <')'>
  cnd       ::=  <'('> expr <','> lst <')'>
  inv       ::=  N <'()'>  |  N <'('> lst <')'>
  <lst>     ::=  expr? | expr (<','> expr?)+
  <_>       ::=  <white+>
  <__>      ::=  <white*>
  I         ::=  #'[0-9]+'
  R         ::=  #'[0-9]+\\.[0-9]+'
  S         ::=  #'\"([^\"]|\\x3B)*\"'  |  #'\\'([^\\']|\\x3B)*\\''
  N         ::=  #'[A-Za-z][A-Z_a-z0-9\\.]*'
  white     ::=  #'[ \\t]'
")
;---------------------------------------------------------------------------------------------------
(defn emitter [ast]
  (insta/transform
    { :expr      (fn expr        [x] x)
      :asn       (fn asn        ([x] x) ([x     y]  (list '= x y)))
      :mch       (fn mch        ([x] x) ([x  y   ]  (list '? x y))
                                        ([x  y  z]  (list '?= x y z)))
      :and       (fn and        ([x] x) ([x     y]  (list '& x y)))
      :alt       (fn alt        ([x] x) ([x  & ys]  (apply list '| x ys)))
      :cat       (fn cat        ([x] x) ([x  & ys]  (apply vector x ys)))
      :at        (fn at         ([x] x) ([x     y]  (list 'at x y)))
      :sum       (fn sum        ([x] x) ([x  op y]  (list (symbol op) x y)))
      :hsh       (fn hsh        ([x] x) ([x     y]  (list 'sharp x y)))
      :div       (fn div        ([x] x) ([x     y]  (list '/ x y)))
      :mul       (fn mul        ([x] x) ([x     y]  (list '* x y)))
      :pct       (fn pct        ([x] x) ([x     y]  (list '% x y)))
      :xp        (fn xp         ([x] x) ([x  op y]  (list (symbol op) x y)))
      :cap       (fn cap        ([x] x) ([x  op y]  (list (symbol op) x y)))
      :ttl       (fn ttl        ([x] x) ([x     y]  (list 'tilde x y)))
      :uop       (fn uop        ([x] x) ([   op y]  (case op
                                                      "@" (list 'at y)
                                                      "#" (list 'sharp y)
                                                      "~" (list 'tilde y)
                                                          (list (symbol op) y))))
      :ndx       (fn ndx        ([n] n) ([n  & xs]  (apply list n xs)))
      :cnd       (fn cnd        ([x] x) ([x  & ys]  (apply vector 'comma x ys)))
      :inv       (fn inv         [f  & xs]          (apply list f xs))
      :N         (fn N           [n]                (symbol n))
      :S         (fn S           [s]                (subs s 1 (subtract (count s) 1)))
      :I         edn/read-string
      :R         edn/read-string
    } ast))
;---------------------------------------------------------------------------------------------------
(def  ε          "")
(def  η          ##NaN)
(def  &ALPHABET  (atom (apply vector (map #(char %) (range 256)))))
(def  &ANCHOR    (atom 0))
(def  &DUMP      (atom 0)); 1, 2, and 3 levels
(def  &ERRLIMIT  (atom 0))
(def  &ERRTEXT   (atom ε))
(def  &ERRTYPE   (atom 0))
(def  &FTRACE    (atom 0))
(def  &FULLLSCAN (atom 0))
(def  &LCASE     (atom "abcdefghijklmnopqrstuvwxyz"))
(def  &MAXLNGTH  (atom 4194304))
(def  &PROFILE   (atom 0))
(def  &TRACE     (atom 0))
(def  &TRIM      (atom 0))
(def  &UCASE     (atom "ABCDEFGHIJKLMNOPQRSTUVWXYZ"))
;---------------------------------------------------------------------------------------------------
; Conversions
(defn     numval [x] (cond
                       (number? x) x
                       (nil? x) 0
                       (string? x) (let [S (.trim ^String x)]
                                     (if (equal S ε) 0
                                       (try (Long/parseLong S)
                                         (catch NumberFormatException E
                                           (try (Double/parseDouble S)
                                             (catch NumberFormatException E
                                               (throw (ex-info "Not numeric" {:value x}))))))))
                       true (throw (ex-info "Not numeric" {:value x}))))
(defn     ncvt   [x] (list 'numval x)); `(try (Integer. ~x) (catch Exception E (try (Float. ~x) (catch Exception E #Nan))))
(defn     scvt   [x] (list 'str x))
(defmacro numcvt [x] `(ncvt ~x)); `(try (Integer. ~x) (catch Exception E (try (Float. ~x) (catch Exception E #Nan))))
(defmacro strcvt [x] `(str ~x))
;---------------------------------------------------------------------------------------------------
; Operators
(defn annihilate    [x]         nil)
(defn match-replace [n s p]     nil)
(defn keyword-value [n]         nil)
(defn dollar-value  [n]         nil)
(defn dot-name      [n]        `(if (list? ~n) ~n (list 'identity ~n)))
(defn $=            [p n])
(defn .=            [p n])
(defn lie           [p]        `(if (nil? ~p) ε nil))
(defn x-2           [op x y]    (list op x y))
(defn x-n           [op x y Ω]  (apply list (conj Ω y x op)))
(defn n-1           [op x]      (list op (numcvt x)))
(defn n-2           [op x y]    (list op (numcvt x) (numcvt y)))
(defn n-n           [op x y Ω]  (apply list op (map ncvt (conj Ω y x))))
(defmacro uneval [x]           `(if (list? ~x) ~x (list '~'identity ~x)))
;---------------------------------------------------------------------------------------------------
; User variables and functions live in GLOBALS: a namespace, an atom of a map, or a mutable java.util.Map.
(def  <GLOBALS> (atom nil)); nil follows *ns*
(defn GLOBALS
  ([]  (GLOBALS *ns*)); at the top of a file, pins that file's namespace
  ([G] (reset! <GLOBALS>
         (cond
           (nil? G)                             nil
           (symbol? G)                          (the-ns G)
           (instance? clojure.lang.Namespace G) G
           (instance? clojure.lang.IAtom G)     G
           (map? G)                             (atom G)
           (instance? java.util.Map G)          G
           true (throw (ex-info "GLOBALS needs a namespace, map, or atom" {:value G}))))))
(defn- globals   []  (or @<GLOBALS> *ns*))
(defn- local     [N] (symbol (name N)))
(defn- internal  [N] (if (re-find #"^&?[A-Z]" (name N)) (find-var (symbol "snobol4.core" (name N))))); uppercase library name
;---------------------------------------------------------------------------------------------------
(defn reference [N]; the var of N, nil if N has none
  (let [G (globals), G-ns? (instance? clojure.lang.Namespace G)]
    (if-let [ns-name (namespace N)]
      (when-let [ns-ref (or (if G-ns? (get (ns-aliases G) (symbol ns-name)))
                            (find-ns (symbol ns-name)))]
        (get (ns-publics ns-ref) (local N)))
      (or (internal N)
          (if G-ns? (let [V (get (ns-map G) (local N))] (if (var? V) V)))))))
(defn $$ [N]; read a variable or function, unset is the null string
  (if-let [V (reference N)] (var-get V)
    (let [G (globals)]
      (cond
        (instance? clojure.lang.Namespace G) ε
        (instance? clojure.lang.IAtom G)     (get @G (local N) ε)
        true                                 (get G  (local N) ε)))))
(defn $$= [N V]; store a variable, uppercase library names are protected
  (if (internal N) (throw (ex-info "Protected name" {:name N})))
  (let [G (globals)]
    (cond
      (instance? clojure.lang.Namespace G) (intern G (local N) V)
      (instance? clojure.lang.IAtom G)     (swap! G assoc (local N) V)
      true                                 (.put ^java.util.Map G (local N) V))
    V))
;---- ----- -------------------------------------------- ------- -- ----- ----------------------------------------------
(definterface &NAME (n []) (n [_]))
(deftype NAME [^:unsynchronized-mutable n] &NAME (n [this] n) (n [this _] (set! n _)))
;---- ----- -------------------------------------------- ------- -- ----- ----------------------------------------------
(defn asgn  ([x]        ##NaN)                   ; unary            programable
            ([n x]      (list '= n x)))          ; binary   0 right assignment
(defn ?     ([x]        (annihilate x))          ; unary            interrogation value annihilation
            ([s p]      (MATCH (seq s) 0 p))     ; binary   1 right match pattern
            ([n s p]    (match-replace n s p)))  ; tertiary 1 right match pattern then replace
(defn ?=    ([n s p]    (match-replace n s p)))  ; tertiary 1 right match pattern then replace
(defn &     ([n]        (keyword-value n))       ; unary            keyword
            ([x y]      ##NaN))                  ; binary   2 left  programable
(defn |     ([x]        ##NaN)                   ; unary            programable
            ([x y]      (x-2 'ALT x y))          ; binary   3 right pattern, alternation
            ([x y & zs] (x-n 'ALT x y zs)))      ; multi    3 right pattern, alternation
(defn at    ([n]        (list 'cursor n))        ; unary            pattern, assign cursor position
            ([x y]      ##NaN))                  ; binary   4 right programable
(defn plus  ([x]        (n-1 Σ+ x))              ; unary            addition
            ([x y]      (n-2 Σ+ x y))            ; binary   6 left  addition
            ([x y & zs] (n-n Σ+ x y zs)))        ; multi    6 left  addition
(defn minus ([x]        (n-1 subtract x))        ; unary            subtraction
            ([x y]      (n-2 subtract x y))      ; binary   6 left  subtraction
            ([x y & zs] (n-n subtract x y zs)))  ; multi    6 left  subtraction
(defn sharp ([x]        ##NaN)                   ; unary            programable
            ([x y]      ##NaN))                  ; binary   7 left  programable
(defn slash ([x]        ##NaN)                   ; unary            programable
            ([x y]      (n-2 divide x y)))       ; binary   8 left  division
(defn star  ([x]        (uneval x))              ; unary            defer evaluation, unevaluated expression
            ([x y]      (n-2 multiply x y))      ; binary   9 left  multiplication
            ([x y & zs] (n-n multiply x y zs)))  ; multi    9 left  multiplication
(defn %     ([x]        ##NaN)                   ; unary            programable
            ([x y]      ##NaN))                  ; binary  10 left  programable
(defn !     ([x]        ##NaN)                   ; unary            programable
            ([x y]      (n-2 'Math/pow x y)))    ; binary  11 right exponentiation
(defn **    ([x y]      (n-2 'Math/pow x y)))    ; binary  11 right exponentiation
(defn $     ([n]        ($$ n))                  ; unary            indirection
            ([x y]      (x-2 $= x y))            ; binary  12 left  immediate assignment
            ([x y & zs] (x-n $= x y zs)))        ; multi   12 left  immediate assignment
(defn .     ([x]        (NAME. x))               ; unary            name
            ([x y]      (x-2 .= x y))            ; binary  12 left  conditional assignment
            ([x y & zs] (x-n .= x y zs)))        ; multi   12 left  conditional assignment
(defn tilde ([x]        (list 'lie x))           ; unary            pattern, negates failure or success
            ([x y]      ##NaN))                  ; binary  13 left  programable
;---------------------------------------------------------------------------------------------------
; Comparison
(defn same [x y] (if (or (string? x) (number? x)) (equal x y) (identical? x y))); value, else object
(defn primitive
      [func default missing cvt condition]
      (list 'defn func
        (list []             missing)
        (list ['x]           (list 'if (condition (cvt 'x) default) ε))
        (list ['x 'y '& '_]  (list 'if (condition (cvt 'x) (cvt 'y)) ε))))
(eval (primitive 'EQ     0   ε ncvt     #(list '==    %1 %2))); Numeric comparison
(eval (primitive 'NE     0 nil ncvt     #(list 'not (list '== %1 %2))))
(eval (primitive 'LE     0   ε ncvt     #(list '<=    %1 %2)))
(eval (primitive 'LT     0 nil ncvt     #(list '<     %1 %2)))
(eval (primitive 'GE     0   ε ncvt     #(list '>=    %1 %2)))
(eval (primitive 'GT     0 nil ncvt     #(list '>     %1 %2)))
(eval (primitive 'LEQ    ε   ε scvt     #(list 'equal %1 %2))); String comparison
(eval (primitive 'LNE    ε nil scvt     #(list 'not=  %1 %2)))
(eval (primitive 'LLE    ε   ε scvt     #(list '<=    (list 'compare %1 %2) 0)))
(eval (primitive 'LLT    ε nil scvt     #(list '<     (list 'compare %1 %2) 0)))
(eval (primitive 'LGE    ε   ε scvt     #(list '>=    (list 'compare %1 %2) 0)))
(eval (primitive 'LGT    ε nil scvt     #(list '>     (list 'compare %1 %2) 0)))
(eval (primitive 'IDENT  ε   ε identity #(list 'same  %1 %2))); Object comparison
(eval (primitive 'DIFFER ε nil identity #(list 'not   (list 'same %1 %2))))
;---------------------------------------------------------------------------------------------------
; Pattern match
(defn charset    [S]      (reduce #(conj %1 %2) #{} S))
(defn ANY        [S]      (list 'ANY$     (charset S)))
(defn BREAK      [S]      (list 'BREAK$   (charset S)))
(defn BREAKX     [S]      (list 'BREAKX$  (charset S)))
(defn NOTANY     [S]      (list 'NOTANY$  (charset S)))
(defn SPAN       [S]      (list 'SPAN$    (charset S)))
(defn ARBNO      [P]      (list 'ARBNO!   P))
(defn FENCE     ([]       (list 'FENCE!    )); FENCE pattern variable
                ([P]      (list 'FENCE!   P))); FENCE pattern function
(defn LEN        [I]      (list 'LEN#     I))
(defn POS        [I]      (list 'POS#     I))
(defn RPOS       [I]      (list 'RPOS#    I))
(defn RTAB       [I]      (list 'RTAB#    I))
(defn TAB        [I]      (list 'TAB#     I))
(def  ARB                 (list 'ARB!      ))
(def  BAL                 (list 'BAL!      ))
(def  REM                 (list 'REM!      ))
(def  ABORT               (list 'ABORT!    ))
(def  FAIL                (list 'FAIL!     ))
(def  SUCCEED             (list 'SUCCEED!  ))
;---------------------------------------------------------------------------------------------------
(defn LEN$$ [s len] (if (<= len 0) s (if (not (seq s)) nil (lazy-seq (cons (first s) (LEN$$ (rest s) (dec len)))))))
;---------------------------------------------------------------------------------------------------
; Scanners
(defn err      [Σ Δ]     [Σ (clojure.core/- -1 Δ)])
(defn ARB!     [Σ Δ Π]   (err nil Δ))
(defn BAL!     [Σ Δ Π]   (err nil Δ))
(defn ARBNO!   [Σ Δ Π]   (err nil Δ))
(defn FENCE!   [Σ Δ Π]   (err nil Δ))
(defn FENCE!!  [Σ Δ Π]   (err nil Δ))
(defn BREAKX$  [Σ Δ Π]   (err nil Δ))
(defn ABORT!   [Σ Δ Π]   (err nil Δ))
(defn SUCCEED! [Σ Δ Π]   [Σ Δ])
(defn FAIL!    [Σ Δ Π]   (err Σ Δ))
(defn POS#     [Σ Δ Π]   (if (equal Δ Π)         [Σ Δ] (err Σ Δ)))
(defn RPOS#    [Σ Δ Π]   (if (equal (count Σ) Π) [Σ Δ] (err Σ Δ)))
(defn ANY$     [Σ Δ Π]   (if (not (seq Σ))       (err Σ Δ) (if     (contains? Π (first Σ)) [(rest Σ) (inc Δ)] (err Σ Δ))))
(defn NOTANY$  [Σ Δ Π]   (if (not (seq Σ))       (err Σ Δ) (if-not (contains? Π (first Σ)) [(rest Σ) (inc Δ)] (err Σ Δ))))
(defn REM!     [Σ Δ Π]   (loop [σ Σ δ Δ    ]     (if (not (seq σ))    [σ δ] (recur (rest σ) (inc δ)))))
(defn LIT$     [Σ Δ Π]   (loop [σ Σ δ Δ π Π]     (if (not (seq π))    [σ δ]
                                                    (if (not (seq σ)) (err σ δ)
                                                      (if (not-equal (first σ) (first π)) (err σ δ)
                                                        (recur (rest σ) (inc δ) (rest π)))))))
(defn LEN#     [Σ Δ Π]   (loop [σ Σ δ Δ    ]     (if (>= δ (Σ+ Δ Π))  [σ δ] (if (not (seq σ)) (err σ δ) (recur (rest σ) (inc δ))))))
(defn TAB#     [Σ Δ Π]   (loop [σ Σ δ Δ    ]     (if (>= δ Π)         [σ δ] (if (not (seq σ)) (err σ δ) (recur (rest σ) (inc δ))))))
(defn RTAB#    [Σ Δ Π]   (loop [σ Σ δ Δ    ]     (if (>= (count σ) Π) [σ δ] (if (not (seq σ)) (err σ δ) (recur (rest σ) (inc δ))))))
(defn SPAN$    [Σ Δ Π]   (loop [σ Σ δ Δ    ]     (if (not (contains? Π (first σ)))
                                                   (if (not-equal δ Δ) [σ δ] (err σ δ))
                                                   (recur (rest σ) (inc δ)))))
(defn BREAK$   [Σ Δ Π]   (loop [σ Σ δ Δ    ]     (if (not (seq σ)) (err σ δ)
                                                   (if (contains? Π (first σ)) [σ δ]
                                                     (recur (rest σ) (inc δ))))))
(defn ALT      [Σ Δ & Π] (loop [        π Π]     (if (not (seq π)) (err Σ Δ)
                                                   (let [[σ δ] (MATCH Σ Δ (first π))]
                                                     (if (>= δ 0) [σ δ]
                                                       (recur (rest π)))))))
(defn SEQ      [Σ Δ & Π] (loop [σ Σ δ Δ π Π]     (if (not (seq π)) [σ δ]
                                                    (let [[σ δ] (MATCH σ δ (first π))]
                                                      (if (< δ 0) [σ δ]
                                                        (recur σ δ (rest π)))))))
(defn MATCH!   [Σ Δ Π]   (cond (string? Π) (LIT$ Σ Δ Π)
                               (seq? Π) (let [[λ & π] Π, λ ($$ λ)] (apply λ Σ Δ π))))
;===================================================================================================
(defn top  [Ψ]   (peek Ψ)); vector stack, constant time
(defn pull [Ψ]   (if Ψ (if-not (empty? Ψ) (pop Ψ)))); protected pop, top is top for list or vector
(defn push [Ψ ζ] (if Ψ (conj Ψ ζ))); ZETA, zipper
(defn 🡡 [Ω]     (top Ω))
(defn 🡥 [Ω ζ]   (push Ω ζ))
(defn 🡧 [Ω]     (pull Ω))
(defn 🡧🡡 [Ω]    (top (pull Ω)))
(defn 🡧🡥 [Ω ζ]  (push (pull Ω) ζ))
(defn 🡧🡧 [Ω]    (pull (pull Ω)))
(comment Ω⭳ Ω⭱ Ω↥ Ω↧ Ω⭶ Ω⭸ Ω⭷ Ω⭹)
;---------------------------------------------------------------------------------------------------
(defn ζΣ   [ζ]      (if ζ (ζ 0))); SIGMA, Subject, String Start, Sequence of characters
(defn ζΔ   [ζ]      (if ζ (ζ 1))); DELTA, start position (Difference from start)
(defn ζσ   [ζ]      (if ζ (ζ 2))); sigma, subject, string end
(defn ζδ   [ζ]      (if ζ (ζ 3))); delta, end position
(defn ζΠ   [ζ]      (if ζ (ζ 4))); PI, Pattern Internal
(defn ζφ   [ζ]      (if ζ (ζ 5))); phi, part internal, pattern-piece iteration
(defn ζΨ   [ζ]      (if ζ (ζ 6))); psi, parent stack internal
(defn ζα   [ζ]      (<= (ζφ ζ) 0)); alpha, is the beginning?
(defn ζω   [ζ]      (>= (ζφ ζ) (count (ζΠ ζ)))); omega, is the end?
(defn ζλ   [ζ]      (cond; lamda, operation, function
                      (nil?        ζ) nil
                      (nil?    (ζΠ ζ)) nil
                      (string? (ζΠ ζ)) 'LIT$
                      (list?   (ζΠ ζ)) (first (ζΠ ζ))
                      (seq?    (ζΠ ζ)) (first (ζΠ ζ))
                      true     (out ["lamda? " (type (ζΠ ζ)) (ζΠ ζ)])))
(defn ζ↓   [ζ]      (let [[Σ Δ _ _ Π φ Ψ] ζ] [Σ Δ Σ Δ (nth Π φ) 1 (🡥 Ψ ζ)])); call down
(defn ζ↑  ([ζ σ δ]  (let [[Σ Δ _ _ _ _ Ψ] ζ, τ (🡡 Ψ)]; return up scan, parent keeps its own entry position
                      (if τ [(ζΣ τ) (ζΔ τ) σ δ (ζΠ τ) (ζφ τ) (🡧 Ψ)] [Σ Δ σ δ nil nil nil])))
          ([ζ]      (ζ↑ ζ (ζσ ζ) (ζδ ζ)))); return up result
(defn ζ→   [ζ]      (let [[_ _ σ δ Π φ Ψ] ζ] [σ δ σ δ Π (inc φ) Ψ])); proceed right
(defn ζ←   [ζ]      (let [[Σ Δ _ _ Π φ Ψ] ζ] [Σ Δ Σ Δ Π (inc φ) Ψ])); receed left
;---------------------------------------------------------------------------------------------------
(defn preview
  ([action X φ] (preview action X 0 0 φ))
  ([action X pos depth φ]
    (str
      (if (> pos 0) " " "")
      (cond
            (nil? X) "nil"
           (char? X) (str "\\" X)
         (string? X) (str "\"" X "\"")
        (integer? X) (str X)
         (symbol? X) (str X)
          (float? X) (str X)
        (>= depth 3) "?"
         (vector? X) (str "[" (reduce str (map #(preview action %1 %2 (inc depth) 0) X (range))) "]")
           (list? X) (str "("
                       (reduce str
                         (map
                           #(cond
                               (equal %2 0) (str %1 " ")
                               (> φ 0)
                                 (cond
                                   (< %2 φ) "."
                                   (> %2 (Σ+ φ 2)) "?"
                                   (>= %2 (Σ+ φ 2)) " ?"
                                   (and (equal %2 φ) (identical? action :succeed)) "."
                                   true (preview action %1 (dec %2) (inc depth) 0)
                                 )
                               true (preview action %1 (dec %2) (inc depth) 0)
                           )
                           X (range)))
                       ")")
            (set? X) (str "\"" (apply str X) "\"")
            true (str " Yikes!!! " (type X))
      ))))
;---------------------------------------------------------------------------------------------------
(def ^:dynamic *animate* false); bind true to print every match step
(defn animate [action λ Σ ζ]
  (if (and *animate* Σ ζ)
    (println
      (format "%16s %3d %16s %-9s %s"
        (str "\"" (apply str (take (ζΔ ζ) Σ)) "\"")
        (ζΔ ζ)
        (str "\"" (apply str (reverse (ζΣ ζ))) "\"")
        (str " " action)
        (preview action (ζΠ ζ) (ζφ ζ))
      ))))
(defn mtrace  [action λ ζ Ω]
  (println (format "%-8s %2s %2s %-5s %2s %-10s %2s %-10s %s %s"
    action (count (ζΨ ζ)) (count Ω) λ (ζΔ ζ) (apply str (ζΣ ζ)) (ζδ ζ) (apply str (ζσ ζ)) (ζφ ζ) (preview (ζΠ ζ)))))
;---------------------------------------------------------------------------------------------------
(defn SCAN [Σ Δ Π]; one attempt at Δ: true, false, or nil for ABORT
  (loop [action :proceed, ζ [(drop Δ Σ) Δ ε ε Π 1 []] Ω []]
    (let [λ (ζλ ζ)]
      (animate action λ Σ ζ)
      (case λ
        nil  (do (if *animate* (println))
                 (case action (:proceed :succeed) true (:recede :fail) false))
        ALT      (case action ;---------------------------------------------------------------------
                   :proceed
                     (if (ζω ζ)    (recur :recede  (🡡 Ω) (🡧 Ω))     ; no more alternatives, also, :fail (ζ↑ ζ) (🡧 Ω)
                                   (recur :proceed (ζ↓ ζ) (🡥 Ω ζ)))  ; try alternate
                   :recede         (recur :proceed (ζ← ζ) Ω)         ; try next alternate, keep left
                   :succeed        (recur :succeed (ζ↑ ζ) Ω)         ; generator suspend (return) match
                   :fail           (recur :recede  (🡡 Ω) (🡧 Ω)))    ; generator reentry, try next
        SEQ      (case action ;---------------------------------------------------------------------
                   :proceed
                     (if (ζω ζ)    (recur :succeed (ζ↑ ζ) Ω)         ; no more subsequents, succeed
                                   (recur :proceed (ζ↓ ζ) Ω))        ; try subsequent
                   :succeed        (recur :proceed (ζ→ ζ) Ω)         ; try next subsequent, go right
                   :fail           (recur :recede  (🡡 Ω) (🡧 Ω)))    ; generator reentry, backtrack
        LIT$      (case action ;---------------------------------------------------------------------
                   :proceed
                   (let [[Σ Δ _ _ Π] ζ
                             [σ δ] (LIT$ Σ Δ Π)]                     ; scan literal
                     (if (>= δ 0)  (recur :succeed (ζ↑ ζ σ δ) Ω)     ; return match
                                   (recur :fail    (ζ↑ ζ Σ Δ) Ω))))  ; signal failure
       ;--------------------------------------------------------------------------------------------
       (ANY$ NOTANY$ SPAN$ BREAK$ BREAKX$ POS# RPOS#)
                 (case action
                   :proceed
                   (let [[Σ Δ _ _ Π] ζ
                             [σ δ] (($$ λ) Σ Δ (second Π))]          ; scan with primitive pattern
                     (if (>= δ 0)  (recur :succeed (ζ↑ ζ σ δ) Ω)     ; return match
                                   (recur :fail    (ζ↑ ζ Σ Δ) Ω))))  ; signal failure
      ; --------------------------------------------------------------------------------------------
        FAIL!                      (recur :recede  (🡡 Ω) (🡧 Ω))     ; signal failure, backtrack
        SUCCEED! (let [[Σ Δ] ζ]    (recur :succeed (ζ↑ ζ Σ Δ) Ω))    ; return epsilon match
       ;--------------------------------------------------------------------------------------------
        ARBNO!   (case action
                   :proceed        (recur :succeed (ζ↑ ζ (ζΣ ζ) (ζΔ ζ)) (🡥 Ω ζ)) ; shy, match null first
                   :recede         (recur :proceed (ζ↓ ζ) Ω)         ; generator reentry, one more instance
                   :succeed
                   (let [[Σ Δ σ δ Π φ Ψ] ζ, ζ′ [σ δ σ δ Π φ Ψ]]
                     (if (equal δ Δ) (recur :recede  (🡡 Ω) (🡧 Ω))   ; null instance, no progress, stop
                                     (recur :succeed (ζ↑ ζ′ σ δ) (🡥 Ω ζ′)))) ; suspend, may extend from here
                   :fail           (recur :recede  (🡡 Ω) (🡧 Ω)))    ; backtrack
       ;--------------------------------------------------------------------------------------------
        FENCE!   (if (equal (count (ζΠ ζ)) 1)
                   (case action                                      ; FENCE, primitive pattern
                     :proceed      (recur :succeed (ζ↑ ζ (ζΣ ζ) (ζΔ ζ)) (🡥 Ω ζ)) ; null, remember the fence
                     :recede       nil)                              ; backed into it, whole match fails
                   (case action                                      ; FENCE(P), φ holds the size of Ω on entry
                     :proceed
                     (let [[Σ Δ _ _ Π _ Ψ] ζ]
                       (recur :proceed [Σ Δ Σ Δ (second Π) 1 (🡥 Ψ [Σ Δ Σ Δ Π (count Ω) Ψ])] Ω))
                     :succeed      (recur :succeed (ζ↑ ζ) (subvec Ω 0 (ζφ ζ))) ; forget alternatives within P
                     :fail         (recur :recede  (🡡 Ω) (🡧 Ω))))   ; backtrack, passes through
       ;--------------------------------------------------------------------------------------------
        ARB!     nil
        BAL!     nil
        ABORT!   nil
       ;--------------------------------------------------------------------------------------------
        (let [[Σ Δ _ _ Π _ Ψ] ζ]                                     ; deferred expression, evaluate now
          (if-not (seq? Π) (throw (ex-info "Not a pattern" {:value Π})))
          (let [P (EVAL! Π)]
            (if (nil? P)   (recur :fail    (ζ↑ ζ Σ Δ) Ω)             ; expression failed, signal failure
                           (recur :proceed [Σ Δ Σ Δ (if (number? P) (str P) P) 1 Ψ] Ω))))
      ))))
;---------------------------------------------------------------------------------------------------
(defn MATCH [Σ Δ Π]; unanchored, nil for failure
  (loop [Δ Δ]
    (let [matched (SCAN Σ Δ Π)]
      (cond
        matched               true
        (nil? matched)        nil
        (< (inc Δ) (count Σ)) (recur (inc Δ))))))
;===================================================================================================
(def  parse-expression  (insta/parser grammar :start :expr))
;===================================================================================================
(defn INVOKE [op & args]
  (case op
    |        (apply | args)
    $        (apply $ args)
    .        (apply . args)
    LEN      (LEN    (first args))
    POS      (POS    (first args))
    RPOS     (RPOS   (first args))
    ANY      (ANY    (first args))
    BREAK    (BREAK  (first args))
    BREAKX   (BREAKX (first args))
    NOTANY   (NOTANY (first args))
    SPAN     (SPAN   (first args))
    FENCE    (apply FENCE args)
    EQ       (apply EQ     args)
    NE       (apply NE     args)
    LE       (apply LE     args)
    LT       (apply LT     args)
    GE       (apply GE     args)
    GT       (apply GT     args)
    LEQ      (apply LEQ    args)
    LNE      (apply LNE    args)
    LLE      (apply LLE    args)
    LLT      (apply LLT    args)
    LGE      (apply LGE    args)
    LGT      (apply LGT    args)
    IDENT    (apply IDENT  args)
    DIFFER   (apply DIFFER args)
    FAIL     FAIL
    identity (first args)
    ?        (let [[s p] args] (? (str s) p))
    =        (let [[N r] args] ($$= N r))
    ?=       (let [[n p R] args] ($$= n (EVAL! R)))
    (let [F ($$ op)]; user function, read from GLOBALS
      (if (ifn? F) (apply F args)
        (throw (ex-info "Undefined function" {:name op}))))
))
;---------------------------------------------------------------------------------------------------
;(comment "Conway's game of life" : life { _ } ←{ ↑ 1 ⍵ ∨ . ∧ 3 4 = + / , -1 0 1 ∘ . ⊖  -1 0 1 ∘ . ⌽ ⊂ ⍵ } ;)
(defn EVAL  [X] (cond (string? X) (let [E (parse-expression X)]
                                    (if (insta/failure? E)
                                      (do (reset! &ERRTEXT (pr-str E)) nil)
                                      (EVAL! (first (emitter E)))))
                      true (EVAL! X)))
(defn EVAL! [E]; Needs to handle failure
  (when E
    (cond
          (nil? E) E
         (char? E) E
        (float? E) E
       (string? E) E
      (integer? E) E
  (equal E 'FENCE) (FENCE)
       (symbol? E) ($$ E)
         (list? E) (let [[op & parms] E]
                     (cond
                       (equal op '.)  (let [[P N]   parms] (INVOKE '. (EVAL! P) N))
                       (equal op '$)  (let [[P N]   parms] (if (next parms) (INVOKE '$ (EVAL! P) N) ($$ (symbol (str (EVAL! P))))))
                       (equal op '=)  (let [[N R]   parms] (INVOKE '= (if (list? N) (symbol (str (EVAL! (second N)))) N) (EVAL! R)))
                       (equal op '?=) (let [[N P R] parms] (INVOKE '?= N (EVAL! P) R))
                       (equal op '&)  (let [[N]     parms] @($$ (symbol (str "&" N))))
                       (and (equal op '*) (nil? (next parms))) (star (first parms))
                       true (let [args (apply vector (map EVAL! parms))]
                              (apply INVOKE op args))))
       (vector? E) (let [Es (map EVAL! E)] (if (every? string? Es) (apply str Es) (apply list 'SEQ Es)))
              true "Yikes! What is E?")))
;---------------------------------------------------------------------------------------------------
(defn -main "SNOBOL4/Clojure." [& args])