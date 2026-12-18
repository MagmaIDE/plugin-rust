# Pure-Janet JetBrains-style language intelligence for rust.

(def- rust-keywords ["as" "async" "await" "break" "const" "continue" "crate" "dyn" "else" "enum" "extern" "false" "fn" "for" "if" "impl" "in" "let" "loop" "match" "mod" "move" "mut" "pub" "ref" "return" "self" "Self" "static" "struct" "super" "trait" "true" "type" "unsafe" "use" "where" "while"])
(def- rust-stdlib ["println!" "eprintln!" "format!" "vec!" "dbg!" "todo!" "unimplemented!" "assert_eq!" "Option" "Result" "Some" "None" "Ok" "Err" "Vec" "String" "HashMap" "Arc" "Mutex"])
(def- rust-symbol-rules [["fn " "function"] ["pub fn " "function"] ["pub(crate) fn " "function"] ["async fn " "function"] ["pub async fn " "function"] ["struct " "struct"] ["pub struct " "struct"] ["enum " "enum"] ["pub enum " "enum"] ["trait " "interface"] ["pub trait " "interface"] ["mod " "module"] ["pub mod " "module"] ["const " "constant"] ["pub const " "constant"]])
(def- rust-import-prefixes ["use " "mod " "extern crate "])

(lang-intel/define "rust"
  {:keywords rust-keywords
    :completions (janet-intel/context-completions "rust" rust-stdlib)
    :formatter (fn [text &] (janet-format/brace text {:indent 4}))
    :analyze (fn [buf path text]
               (janet-intel/analyze-text "rust" buf path text rust-symbol-rules rust-import-prefixes))
    :hover (janet-intel/hover-with-ast "rust")
    :inspections [(janet-intel/todo-inspection "rust")
                  (janet-intel/trailing-ws-inspection "rust")]
    :intentions [(janet-intel/flip-eq-intention "rust")
                 (janet-intel/doc-comment-intention "rust" "///")]})
