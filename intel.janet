# Pure-Janet JetBrains-style language intelligence for Rust.

(def rust-keywords ["as" "async" "await" "break" "const" "continue" "crate" "dyn" "else" "enum" "extern" "false" "fn" "for" "if" "impl" "in" "let" "loop" "match" "mod" "move" "mut" "pub" "ref" "return" "self" "Self" "static" "struct" "super" "trait" "true" "type" "unsafe" "use" "where" "while"])
(def rust-stdlib ["println!" "eprintln!" "format!" "vec!" "dbg!" "todo!" "unimplemented!" "assert_eq!" "Option" "Result" "Some" "None" "Ok" "Err" "Vec" "String" "HashMap" "Arc" "Mutex"])
(def rust-symbol-rules [["fn " "function"] ["pub fn " "function"] ["pub(crate) fn " "function"] ["async fn " "function"] ["pub async fn " "function"] ["struct " "struct"] ["pub struct " "struct"] ["enum " "enum"] ["pub enum " "enum"] ["trait " "interface"] ["pub trait " "interface"] ["mod " "module"] ["pub mod " "module"] ["const " "constant"] ["pub const " "constant"]])
(def rust-import-prefixes ["use " "mod " "extern crate "])

(def- rust-plugin-dir (dyn :magma/plugin-dir))
(when rust-plugin-dir
  (def env (curenv))
  (dofile (string rust-plugin-dir "/rust_stdlib.janet") :env env)
  (dofile (string rust-plugin-dir "/rust_ast.janet") :env env)
  (dofile (string rust-plugin-dir "/rust_types.janet") :env env))

(defn- rust-analyze [buf path text]
  (rust-ast/index-text path text)
  (janet-intel/analyze-text "rust" buf path text rust-symbol-rules rust-import-prefixes))

(command/define "rust-check-diagnostics"
  (fn [&]
    (def res (process/run "cargo" @["check" "--message-format=json"]))
    (def parsed (build/parse-cargo-json (or (get res :stdout) "")))
    (def by-file @{})
    (each d parsed
      (def f (get d :file ""))
      (when (> (length f) 0)
        (unless (get by-file f) (put by-file f @[]))
        (array/push (get by-file f)
                    [(get d :line 1) (get d :column 0) (get d :severity "warning") (get d :message "")])))
    (eachp [f ds] by-file
      (semantic/publish-diagnostics "cargo-check" f ds))
    (editor/echo (string "cargo check: " (length parsed) " diagnostics"))))

(lang-intel/define "rust"
  {:keywords rust-keywords
   :completions rust-types/completions
   :formatter (fn [text &] (janet-format/brace text {:indent 4}))
   :analyze rust-analyze
   :inlay-hints rust-types/inlay-hints
   :hover rust-types/hover
   :inspections [(janet-intel/todo-inspection "rust")
                 (janet-intel/trailing-ws-inspection "rust")]
   :intentions [(janet-intel/flip-eq-intention "rust")
                (janet-intel/doc-comment-intention "rust" "///")]})
