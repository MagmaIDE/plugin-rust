# Chained type inference, generic substitution, inlay hints, hover, and dot-completion for Rust.

(defn- strip-ref [ty]
  (var s (string/trim (or ty "")))
  (while (or (string/has-prefix? "&mut " s) (string/has-prefix? "&" s))
    (set s (string/trim (if (string/has-prefix? "&mut " s) (string/slice s 5) (string/slice s 1)))))
  (when (and (string/has-prefix? "'" s) (string/find " " s))
    (set s (string/trim (string/slice s (+ 1 (string/find " " s))))))
  s)

(defn rust-types/base-type [ty]
  (def s (strip-ref ty))
  (if-let [lt (string/find "<" s)]
    (string/trim (string/slice s 0 lt))
    s))

(defn- type-args [ty]
  (def s (strip-ref ty))
  (def out @[])
  (when-let [lt (string/find "<" s)]
    (when (string/has-suffix? ">" s)
      (def inner (string/slice s (+ lt 1) (- (length s) 1)))
      (var depth 0)
      (var start 0)
      (for i 0 (length inner)
        (def b (in inner i))
        (cond
          (= b 60) (++ depth)
          (= b 62) (set depth (max 0 (- depth 1)))
          (and (= b 44) (= depth 0))
          (do (array/push out (string/trim (string/slice inner start i)))
              (set start (+ i 1)))))
      (def tail (string/trim (string/slice inner start)))
      (when (> (length tail) 0) (array/push out tail))))
  out)

(defn- subst-generics [ret receiver-ty]
  (when ret
    (def args (type-args receiver-ty))
    (var r (string/replace-all "Self" (strip-ref receiver-ty) ret))
    (when (> (length args) 0)
      (def t0 (in args 0))
      (set r (string/replace-all "<T>" (string "<" t0 ">") r))
      (set r (string/replace-all "<&T>" (string "<&" t0 ">") r))
      (set r (string/replace-all "<K>" (string "<" t0 ">") r))
      (set r (string/replace-all "<&K>" (string "<&" t0 ">") r))
      (when (= r "T") (set r t0))
      (when (= r "&T") (set r (string "&" t0))))
    (when (> (length args) 1)
      (def t1 (in args 1))
      (set r (string/replace-all "<V>" (string "<" t1 ">") r))
      (set r (string/replace-all "<&V>" (string "<&" t1 ">") r))
      (set r (string/replace-all "<E>" (string "<" t1 ">") r))
      (when (= r "V") (set r t1))
      (when (= r "&V") (set r (string "&" t1))))
    r))

(defn- split-chain [expr]
  (def parts @[])
  (var depth 0)
  (var in-str false)
  (var start 0)
  (for i 0 (length expr)
    (def b (in expr i))
    (cond
      (= b 34) (set in-str (not in-str))
      in-str nil
      (or (= b 40) (= b 91) (= b 123)) (++ depth)
      (or (= b 41) (= b 93) (= b 125)) (set depth (max 0 (- depth 1)))
      (and (= b 46) (= depth 0))
      (do (array/push parts (string/trim (string/slice expr start i)))
          (set start (+ i 1)))))
  (array/push parts (string/trim (string/slice expr start)))
  parts)

(defn- unwrap-try [ty]
  (def args (type-args ty))
  (if (and (> (length args) 0)
           (or (= (rust-types/base-type ty) "Option") (= (rust-types/base-type ty) "Result")))
    (in args 0)
    ty))

(defn- infer-head [seg locals]
  (var s (string/trim seg))
  (var q false)
  (when (string/has-suffix? "?" s)
    (set q true)
    (set s (string/trim (string/slice s 0 (- (length s) 1)))))
  (def ty
    (or
      (when (empty? s) nil)
      (when (or (string/has-prefix? "\"" s) (string/has-prefix? "r#\"" s)) "&str")
      (when (or (= s "true") (= s "false")) "bool")
      (when (string/has-prefix? "vec![" s) "Vec<_>")
      (when (string/has-prefix? "format!(" s) "String")
      (when (string/has-prefix? "Some(" s)
        (let [inner (string/slice s 5 (max 5 (- (length s) 1)))
              it (or (infer-head inner locals) "_")]
          (string "Option<" it ">")))
      (when (string/has-prefix? "Ok(" s)
        (let [inner (string/slice s 3 (max 3 (- (length s) 1)))
              it (or (infer-head inner locals) "_")]
          (string "Result<" it ", _>")))
      (when-let [dc (string/find "::" s)]
        (def lhs (string/trim (string/slice s 0 dc)))
        (def rhs (string/slice s (+ dc 2)))
        (def mname (if-let [p (string/find "(" rhs)] (string/slice rhs 0 p) rhs))
        (if-let [ms (get-in *rust-methods* [(rust-types/base-type lhs) mname])
                 rt (get ms :return-type)]
          (subst-generics rt lhs)
          (when (and (> (length lhs) 0) (>= (in lhs 0) 65) (<= (in lhs 0) 90)) lhs)))
      (when-let [brace (string/find "{" s)]
        (def cand (string/trim (string/slice s 0 brace)))
        (when (and (> (length cand) 0) (>= (in cand 0) 65) (<= (in cand 0) 90)
                   (nil? (string/find " " cand)))
          cand))
      (when-let [p (string/find "(" s)]
        (def cname (string/trim (string/slice s 0 p)))
        (when-let [st (stubs/lookup "rust" cname)] (get st :return-type)))
      (get locals s)
      (when (and (string/has-prefix? "&" s) (get locals (strip-ref s)))
        (string "&" (get locals (strip-ref s))))
      (when (scan-number s) (if (string/find "." s) "f64" "i32"))))
  (if (and ty q) (unwrap-try ty) ty))

(defn rust-types/infer
  "Infer the Rust type of `expr` (including chained `.field` and `.method()` calls)."
  [expr locals]
  (var e (string/trim (or expr "")))
  (when (string/has-suffix? ";" e) (set e (string/trim (string/slice e 0 (- (length e) 1)))))
  (when (empty? e) (break nil))
  (def segs (split-chain e))
  (var cur (infer-head (in segs 0) locals))
  (for i 1 (length segs)
    (unless cur (break))
    (var seg (in segs i))
    (var q false)
    (when (string/has-suffix? "?" seg)
      (set q true)
      (set seg (string/trim (string/slice seg 0 (- (length seg) 1)))))
    (def base (rust-types/base-type cur))
    (if-let [p (string/find "(" seg)]
      (let [mname (string/trim (string/slice seg 0 p))
            ms (get-in *rust-methods* [base mname])]
        (set cur (when (and ms (get ms :return-type))
                   (subst-generics (get ms :return-type) cur))))
      (let [fld (get-in *rust-fields* [base seg])]
        (set cur (when fld (get fld :type)))))
    (when (and cur q) (set cur (unwrap-try cur))))
  cur)

(defn- scan-locals [text]
  (def lines (string/split "\n" text))
  (def locals @{})
  (def hints @[])
  (var cur-impl nil)
  (for i 0 (length lines)
    (def raw (in lines i))
    (def trimmed (string/trim raw))
    (when (string/has-prefix? "impl " trimmed)
      (def rest (string/trim (string/slice trimmed 5)))
      (def owner (if-let [b (or (string/find "{" rest) (string/find " " rest))]
                   (string/trim (string/slice rest 0 b)) rest))
      (set cur-impl (rust-types/base-type owner))
      (put locals "self" cur-impl))
    (when (or (string/has-prefix? "fn " trimmed) (string/has-prefix? "pub fn " trimmed)
              (string/has-prefix? "pub(crate) fn " trimmed) (string/has-prefix? "async fn " trimmed))
      (when-let [p (string/find "(" trimmed)
                 cp (string/find ")" trimmed p)]
        (each [pn pt] (rust-ast/parse-params (string/slice trimmed p (+ cp 1)))
          (when (> (length pt) 0) (put locals pn pt)))))
    (var lpref nil)
    (each p ["let mut " "let "]
      (when (string/has-prefix? p trimmed) (set lpref p) (break)))
    (when lpref
      (def after (string/slice trimmed (length lpref)))
      (when-let [eq (string/find "=" after)]
        (def lhs (string/trim (string/slice after 0 eq)))
        (def rhs (string/slice after (+ eq 1)))
        (if-let [c (string/find ":" lhs)]
          (put locals (string/trim (string/slice lhs 0 c)) (string/trim (string/slice lhs (+ c 1))))
          (when (and (> (length lhs) 0) (nil? (string/find " " lhs)))
            (when-let [ty (rust-types/infer rhs locals)]
              (put locals lhs ty)
              (when-let [pos (string/find lhs raw)]
                (array/push hints [i (+ pos (length lhs)) (string ": " ty)]))))))))
  [locals hints])

(defn rust-types/inlay-hints [_buf _path text]
  (let [[_locals type-hints] (scan-locals text)]
    (def param-hints (filter |(not (string/has-prefix? ": " (in $ 2)))
                             (janet-intel/default-inlay-hints "rust" text)))
    (array/concat @[] type-hints param-hints)))

(defn rust-types/hover [word buf &opt ev]
  (def text (when buf (buffer/slice buf 0 (buffer/len buf))))
  (def locals (if text (in (scan-locals text) 0) @{}))
  (def line-text (when ev (get ev :line-text)))
  (def out @[])
  (when (and line-text (string/find (string "." word) line-text))
    (def idx (string/find (string "." word) line-text))
    (def before (string/trim (string/slice line-text 0 idx)))
    (def recv-expr (last (string/split " " before)))
    (when-let [rty (rust-types/infer recv-expr locals)]
      (def base (rust-types/base-type rty))
      (if-let [ms (get-in *rust-methods* [base word])]
        (do
          (array/push out ["code" (get ms :signature)])
          (when-let [d (get ms :doc)] (array/push out ["gap" ""]) (array/push out ["text" d]))
          (array/push out ["meta" (string base " · " (get ms :file "std"))]))
        (when-let [fld (get-in *rust-fields* [base word])]
          (array/push out ["code" (string word ": " (get fld :type))])
          (when-let [d (get fld :doc)] (array/push out ["gap" ""]) (array/push out ["text" d]))
          (array/push out ["meta" (string base " · " (get fld :file) ":" (get fld :line))])))))
  (if (not (empty? out))
    out
    (if-let [lty (get locals word)]
      @[["code" (string "let " word ": " lty)]]
      (janet-intel/hover-lines "rust" word buf ev))))

(defn rust-types/completions [ctx]
  (def buf (get ctx :buffer-id))
  (def prefix (string/ascii-lower (or (get ctx :prefix) "")))
  (def out @[])
  (when buf
    (def text (buffer/slice buf 0 (buffer/len buf)))
    (def off (or (try (buffer/cursor buf) ([_] 0)) 0))
    (def before (string/slice text (max 0 (- off 80)) off))
    (when-let [dot (string/find "." before)]
      (def after-dot (string/slice before (+ dot 1)))
      (when (nil? (string/find " " after-dot))
        (def recv (last (string/split " " (string/trim (string/slice before 0 dot)))))
        (def locals (in (scan-locals text) 0))
        (when-let [rty (rust-types/infer recv locals)]
          (def base (rust-types/base-type rty))
          (eachp [fname fld] (get *rust-fields* base @{})
            (when (or (empty? prefix) (string/has-prefix? prefix (string/ascii-lower fname)))
              (array/push out {:label fname :kind "field" :detail (get fld :type "") :insert fname})))
          (eachp [mname ms] (get *rust-methods* base @{})
            (when (or (empty? prefix) (string/has-prefix? prefix (string/ascii-lower mname)))
              (array/push out {:label mname :kind "method" :detail (get ms :return-type "") :insert mname})))))))
  (if (> (length out) 0)
    out
    ((janet-intel/context-completions "rust" rust-stdlib) ctx)))
