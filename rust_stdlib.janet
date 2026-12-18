# Rust standard library type & method stubs for pure-Janet intelligence.
#
# Generic placeholders (`T`, `E`, `K`, `V`, `Self`) are substituted against
# the receiver's concrete type arguments by `rust_types.janet`.

(var *rust-methods* @{})
(var *rust-fields* @{})
(var *rust-types* @{})

(defn rust-stub/add-method [owner name spec]
  (var tbl (get *rust-methods* owner))
  (unless tbl (set tbl @{}) (put *rust-methods* owner tbl))
  (put tbl name (merge {:owner owner :name name} spec)))

(defn rust-stub/add-field [owner name spec]
  (var tbl (get *rust-fields* owner))
  (unless tbl (set tbl @{}) (put *rust-fields* owner tbl))
  (put tbl name (merge {:owner owner :name name} spec)))

(defn rust-stub/add-type [name spec]
  (put *rust-types* name (merge {:name name} spec)))

(defn- seed-methods [owner defs]
  (each [name sig params ret dstr] defs
    (rust-stub/add-method owner name
      {:signature sig :params params :return-type ret :doc dstr :file "std" :line 1})))

(seed-methods "Vec"
  [["new" "pub const fn new() -> Vec<T>" @[] "Vec<T>" "Constructs a new, empty `Vec<T>`."]
   ["with_capacity" "pub fn with_capacity(capacity: usize) -> Vec<T>" [["capacity" "usize"]] "Vec<T>" "Constructs a new, empty `Vec<T>` with at least the specified capacity."]
   ["push" "pub fn push(&mut self, value: T)" [["value" "T"]] "()" "Appends an element to the back of a collection."]
   ["pop" "pub fn pop(&mut self) -> Option<T>" @[] "Option<T>" "Removes the last element from a vector and returns it, or `None` if empty."]
   ["len" "pub fn len(&self) -> usize" @[] "usize" "Returns the number of elements in the vector."]
   ["is_empty" "pub fn is_empty(&self) -> bool" @[] "bool" "Returns `true` if the vector contains no elements."]
   ["first" "pub fn first(&self) -> Option<&T>" @[] "Option<&T>" "Returns the first element of the slice, or `None` if it is empty."]
   ["last" "pub fn last(&self) -> Option<&T>" @[] "Option<&T>" "Returns the last element of the slice, or `None` if it is empty."]
   ["get" "pub fn get(&self, index: usize) -> Option<&T>" [["index" "usize"]] "Option<&T>" "Returns a reference to an element at `index`, or `None` if out of bounds."]
   ["iter" "pub fn iter(&self) -> Iter<'_, T>" @[] "Iter<T>" "Returns an iterator over the slice."]
   ["into_iter" "pub fn into_iter(self) -> IntoIter<T>" @[] "Iter<T>" "Creates a consuming iterator from the vector."]
   ["contains" "pub fn contains(&self, x: &T) -> bool" [["x" "&T"]] "bool" "Returns `true` if the slice contains an element with the given value."]
   ["clear" "pub fn clear(&mut self)" @[] "()" "Clears the vector, removing all values."]
   ["join" "pub fn join(&self, sep: &str) -> String" [["sep" "&str"]] "String" "Flattens a slice of strings into a single `String`, placing `sep` between each."]
   ["clone" "pub fn clone(&self) -> Self" @[] "Self" "Returns a duplicate of the value."]])

(seed-methods "String"
  [["new" "pub const fn new() -> String" @[] "String" "Creates a new empty `String`."]
   ["from" "pub fn from(s: &str) -> String" [["s" "&str"]] "String" "Converts a `&str` into a `String`."]
   ["len" "pub fn len(&self) -> usize" @[] "usize" "Returns the length of this `String`, in bytes."]
   ["is_empty" "pub fn is_empty(&self) -> bool" @[] "bool" "Returns `true` if this `String` has a length of zero."]
   ["as_str" "pub fn as_str(&self) -> &str" @[] "&str" "Extracts a string slice containing the entire `String`."]
   ["as_bytes" "pub fn as_bytes(&self) -> &[u8]" @[] "&[u8]" "Returns a byte slice of this `String`'s contents."]
   ["push_str" "pub fn push_str(&mut self, string: &str)" [["string" "&str"]] "()" "Appends a given string slice onto the end of this `String`."]
   ["trim" "pub fn trim(&self) -> &str" @[] "&str" "Returns a string slice with leading and trailing whitespace removed."]
   ["split" "pub fn split(&self, pat: &str) -> Split<'_, &str>" [["pat" "&str"]] "Iter<&str>" "An iterator over substrings of this string slice, separated by `pat`."]
   ["lines" "pub fn lines(&self) -> Lines<'_>" @[] "Iter<&str>" "An iterator over the lines of a string."]
   ["contains" "pub fn contains(&self, pat: &str) -> bool" [["pat" "&str"]] "bool" "Returns `true` if the given pattern matches a sub-slice of this string slice."]
   ["starts_with" "pub fn starts_with(&self, pat: &str) -> bool" [["pat" "&str"]] "bool" "Returns `true` if the given pattern matches a prefix of this string slice."]
   ["ends_with" "pub fn ends_with(&self, pat: &str) -> bool" [["pat" "&str"]] "bool" "Returns `true` if the given pattern matches a suffix of this string slice."]
   ["replace" "pub fn replace(&self, from: &str, to: &str) -> String" [["from" "&str"] ["to" "&str"]] "String" "Replaces all matches of a pattern with another string."]
   ["to_string" "pub fn to_string(&self) -> String" @[] "String" "Converts the given value to a `String`."]
   ["to_owned" "pub fn to_owned(&self) -> String" @[] "String" "Creates owned data from borrowed data."]
   ["clone" "pub fn clone(&self) -> Self" @[] "Self" "Returns a duplicate of the value."]])

(put *rust-methods* "str" (get *rust-methods* "String"))

(seed-methods "Option"
  [["is_some" "pub const fn is_some(&self) -> bool" @[] "bool" "Returns `true` if the option is a `Some` value."]
   ["is_none" "pub const fn is_none(&self) -> bool" @[] "bool" "Returns `true` if the option is a `None` value."]
   ["unwrap" "pub fn unwrap(self) -> T" @[] "T" "Returns the contained `Some` value, panicking if `None`."]
   ["unwrap_or" "pub fn unwrap_or(self, default: T) -> T" [["default" "T"]] "T" "Returns the contained `Some` value or a provided default."]
   ["unwrap_or_default" "pub fn unwrap_or_default(self) -> T" @[] "T" "Returns the contained `Some` value or the default for `T`."]
   ["expect" "pub fn expect(self, msg: &str) -> T" [["msg" "&str"]] "T" "Returns the contained `Some` value, panicking with `msg` if `None`."]
   ["as_ref" "pub const fn as_ref(&self) -> Option<&T>" @[] "Option<&T>" "Converts from `&Option<T>` to `Option<&T>`."]
   ["cloned" "pub fn cloned(self) -> Option<T>" @[] "Option<T>" "Maps an `Option<&T>` to an `Option<T>` by cloning."]
   ["take" "pub fn take(&mut self) -> Option<T>" @[] "Option<T>" "Takes the value out of the option, leaving a `None` in its place."]
   ["clone" "pub fn clone(&self) -> Self" @[] "Self" "Returns a duplicate of the value."]])

(seed-methods "Result"
  [["is_ok" "pub const fn is_ok(&self) -> bool" @[] "bool" "Returns `true` if the result is `Ok`."]
   ["is_err" "pub const fn is_err(&self) -> bool" @[] "bool" "Returns `true` if the result is `Err`."]
   ["unwrap" "pub fn unwrap(self) -> T" @[] "T" "Returns the contained `Ok` value, panicking if `Err`."]
   ["unwrap_or" "pub fn unwrap_or(self, default: T) -> T" [["default" "T"]] "T" "Returns the contained `Ok` value or a provided default."]
   ["expect" "pub fn expect(self, msg: &str) -> T" [["msg" "&str"]] "T" "Returns the contained `Ok` value, panicking with `msg` if `Err`."]
   ["ok" "pub fn ok(self) -> Option<T>" @[] "Option<T>" "Converts from `Result<T, E>` to `Option<T>`."]
   ["err" "pub fn err(self) -> Option<E>" @[] "Option<E>" "Converts from `Result<T, E>` to `Option<E>`."]
   ["as_ref" "pub const fn as_ref(&self) -> Result<&T, &E>" @[] "Result<&T, &E>" "Converts from `&Result<T, E>` to `Result<&T, &E>`."]
   ["clone" "pub fn clone(&self) -> Self" @[] "Self" "Returns a duplicate of the value."]])

(seed-methods "HashMap"
  [["new" "pub fn new() -> HashMap<K, V>" @[] "HashMap<K, V>" "Creates an empty `HashMap`."]
   ["insert" "pub fn insert(&mut self, k: K, v: V) -> Option<V>" [["k" "K"] ["v" "V"]] "Option<V>" "Inserts a key-value pair into the map."]
   ["get" "pub fn get(&self, k: &K) -> Option<&V>" [["k" "&K"]] "Option<&V>" "Returns a reference to the value corresponding to the key."]
   ["remove" "pub fn remove(&mut self, k: &K) -> Option<V>" [["k" "&K"]] "Option<V>" "Removes a key from the map, returning the value if previously present."]
   ["contains_key" "pub fn contains_key(&self, k: &K) -> bool" [["k" "&K"]] "bool" "Returns `true` if the map contains a value for the specified key."]
   ["len" "pub fn len(&self) -> usize" @[] "usize" "Returns the number of elements in the map."]
   ["is_empty" "pub fn is_empty(&self) -> bool" @[] "bool" "Returns `true` if the map contains no elements."]
   ["keys" "pub fn keys(&self) -> Keys<'_, K, V>" @[] "Iter<&K>" "An iterator visiting all keys in arbitrary order."]
   ["values" "pub fn values(&self) -> Values<'_, K, V>" @[] "Iter<&V>" "An iterator visiting all values in arbitrary order."]
   ["clear" "pub fn clear(&mut self)" @[] "()" "Clears the map, removing all key-value pairs."]])

(put *rust-methods* "BTreeMap" (get *rust-methods* "HashMap"))

(seed-methods "Iter"
  [["next" "fn next(&mut self) -> Option<T>" @[] "Option<T>" "Advances the iterator and returns the next value."]
   ["collect" "fn collect<B>(self) -> Vec<T>" @[] "Vec<T>" "Transforms an iterator into a collection."]
   ["count" "fn count(self) -> usize" @[] "usize" "Consumes the iterator, counting the number of iterations."]
   ["any" "fn any<F>(&mut self, f: F) -> bool" [["f" "F"]] "bool" "Tests if any element of the iterator matches a predicate."]
   ["all" "fn all<F>(&mut self, f: F) -> bool" [["f" "F"]] "bool" "Tests if every element of the iterator matches a predicate."]
   ["find" "fn find<P>(&mut self, predicate: P) -> Option<T>" [["predicate" "P"]] "Option<T>" "Searches for an element of an iterator that satisfies a predicate."]
   ["cloned" "fn cloned(self) -> Iter<T>" @[] "Iter<T>" "Creates an iterator which clones all of its elements."]
   ["copied" "fn copied(self) -> Iter<T>" @[] "Iter<T>" "Creates an iterator which copies all of its elements."]])

(seed-methods "PathBuf"
  [["new" "pub fn new() -> PathBuf" @[] "PathBuf" "Allocates an empty `PathBuf`."]
   ["join" "pub fn join(&self, path: &str) -> PathBuf" [["path" "&str"]] "PathBuf" "Creates an owned `PathBuf` with `path` adjoined to `self`."]
   ["parent" "pub fn parent(&self) -> Option<&Path>" @[] "Option<&Path>" "Returns the `Path` without its final component, if there is one."]
   ["exists" "pub fn exists(&self) -> bool" @[] "bool" "Returns `true` if the path points at an existing entity."]
   ["is_file" "pub fn is_file(&self) -> bool" @[] "bool" "Returns `true` if the path exists on disk and points at a regular file."]
   ["is_dir" "pub fn is_dir(&self) -> bool" @[] "bool" "Returns `true` if the path exists on disk and points at a directory."]
   ["to_string_lossy" "pub fn to_string_lossy(&self) -> Cow<'_, str>" @[] "String" "Converts a `Path` to a string, replacing invalid UTF-8 sequences."]])

(put *rust-methods* "Path" (get *rust-methods* "PathBuf"))
(seed-methods "Arc" [["new" "pub fn new(data: T) -> Arc<T>" [["data" "T"]] "Arc<T>" "Constructs a new `Arc<T>`."]
                     ["clone" "pub fn clone(&self) -> Self" @[] "Self" "Makes a clone of the `Arc` pointer."]])
(seed-methods "Mutex" [["new" "pub fn new(t: T) -> Mutex<T>" [["t" "T"]] "Mutex<T>" "Creates a new mutex in an unlocked state."]
                       ["lock" "pub fn lock(&self) -> Result<T, PoisonError>" @[] "Result<T, PoisonError>" "Acquires a mutex, blocking the current thread until able to do so."]])
