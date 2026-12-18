# Tree-sitter AST extractor for Rust (multi-line signatures, impl methods, struct fields, docs).

(def- q-functions
  "(function_item name: (identifier) @name parameters: (parameters) @params return_type: (_)? @ret) @item")

(def- q-impls
  "(impl_item type: (_) @owner body: (declaration_list (function_item name: (identifier) @name parameters: (parameters) @params return_type: (_)? @ret) @item))")

(def- q-structs
  "(struct_item name: (type_identifier) @owner body: (field_declaration_list (field_declaration name: (field_identifier) @fname type: (_) @ftype) @field))")

(def- q-types
  "[(struct_item name: (type_identifier) @name) @item (enum_item name: (type_identifier) @name) @item (trait_item name: (type_identifier) @name) @item]")

(defn- doc-above [lines line-1based]
  (def out @[])
  (var i (- line-1based 2))
  (while (>= i 0)
    (def t (string/trim (in lines i)))
    (cond
      (string/has-prefix? "///" t) (do (array/push out (string/trim (string/slice t 3))) (-- i))
      (string/has-prefix? "#[" t) (-- i)
      (break)))
  (when (> (length out) 0)
    (string/join (reverse out) "\n")))

(defn- strip-generics [ty]
  (def t (string/trim ty))
  (if-let [lt (string/find "<" t)]
    (string/trim (string/slice t 0 lt))
    t))

(defn rust-ast/parse-params [params-text]
  (def out @[])
  (def s (string/trim params-text))
  (def inner (if (and (string/has-prefix? "(" s) (string/has-suffix? ")" s))
               (string/slice s 1 (- (length s) 1))
               s))
  (var depth 0)
  (var start 0)
  (def parts @[])
  (for i 0 (length inner)
    (def b (in inner i))
    (cond
      (or (= b 40) (= b 91) (= b 123) (= b 60)) (++ depth)
      (or (= b 41) (= b 93) (= b 125) (= b 62)) (set depth (max 0 (- depth 1)))
      (and (= b 44) (= depth 0))
      (do (array/push parts (string/trim (string/slice inner start i)))
          (set start (+ i 1)))))
  (def tail (string/trim (string/slice inner start)))
  (when (> (length tail) 0) (array/push parts tail))
  (each raw parts
    (def t (string/trim (string/replace-all "\n" " " raw)))
    (unless (or (empty? t) (= t "self") (= t "&self") (= t "&mut self")
                (string/has-prefix? "self:" t))
      (when-let [colon (string/find ":" t)]
        (var pname (string/trim (string/slice t 0 colon)))
        (when (string/has-prefix? "mut " pname)
          (set pname (string/trim (string/slice pname 4))))
        (def ptype (string/trim (string/slice t (+ colon 1))))
        (when (> (length pname) 0)
          (array/push out [pname ptype])))))
  out)

(defn- compact-sig [item-text]
  (var s (if-let [b (string/find "{" item-text)]
           (string/slice item-text 0 b)
           item-text))
  (set s (string/replace-all "\n" " " s))
  (while (string/find "  " s) (set s (string/replace-all "  " " " s)))
  (string/trim s))

(defn rust-ast/index-text
  "Extract multi-line functions, impl methods, struct fields, and types using Tree-sitter AST."
  [path text]
  (unless (ts/has-language "rust") (break 0))
  (def lines (string/split "\n" text))
  (var lang-tbl (get *stub-index* "rust"))
  (unless lang-tbl (set lang-tbl @{}) (put *stub-index* "rust" lang-tbl))
  (var count 0)

  (each m (or (ts/matches-text "rust" text q-types) @[])
    (when-let [nm (get m :name)
               it (get m :item)]
      (def name (get nm :text))
      (def line (get it :line 1))
      (def sig (compact-sig (get it :text "")))
      (def dstr (doc-above lines line))
      (def kind (cond (string/find "enum " sig) "enum"
                      (string/find "trait " sig) "interface"
                      "struct"))
      (def entry {:name name :kind kind :file path :line line
                  :signature sig :params @[] :return-type nil :doc dstr})
      (rust-stub/add-type name entry)
      (put lang-tbl name entry)
      (++ count)))

  (each m (or (ts/matches-text "rust" text q-structs) @[])
    (when-let [ow (get m :owner)
               fnm (get m :fname)
               fty (get m :ftype)
               fld (get m :field)]
      (def owner (strip-generics (get ow :text "")))
      (def fname (get fnm :text ""))
      (def ftype (string/trim (get fty :text "")))
      (def line (get fld :line 1))
      (rust-stub/add-field owner fname
        {:type ftype :signature (compact-sig (get fld :text ""))
         :doc (doc-above lines line) :file path :line line})
      (++ count)))

  (def impl-starts @{})
  (each m (or (ts/matches-text "rust" text q-impls) @[])
    (when-let [ow (get m :owner)
               nm (get m :name)
               pr (get m :params)
               it (get m :item)]
      (def owner (strip-generics (get ow :text "")))
      (def name (get nm :text ""))
      (def line (get it :line 1))
      (put impl-starts (get it :start) true)
      (def ret (when-let [r (get m :ret)] (string/trim (get r :text ""))))
      (def entry {:name name :kind "method" :owner owner :file path :line line
                  :signature (compact-sig (get it :text ""))
                  :params (rust-ast/parse-params (get pr :text ""))
                  :return-type ret
                  :doc (doc-above lines line)})
      (rust-stub/add-method owner name entry)
      (unless (get lang-tbl name) (put lang-tbl name entry))
      (++ count)))

  (each m (or (ts/matches-text "rust" text q-functions) @[])
    (when-let [nm (get m :name)
               pr (get m :params)
               it (get m :item)]
      (unless (get impl-starts (get it :start))
        (def name (get nm :text ""))
        (def line (get it :line 1))
        (def ret (when-let [r (get m :ret)] (string/trim (get r :text ""))))
        (put lang-tbl name {:name name :kind "function" :file path :line line
                            :signature (compact-sig (get it :text ""))
                            :params (rust-ast/parse-params (get pr :text ""))
                            :return-type ret
                            :doc (doc-above lines line)})
        (++ count))))
  count)
