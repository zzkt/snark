# -*- mode: janet; -*-
# graphs/export/common: shared export

(import deft :prefix "")
(import ../util :prefix "")
(import ../record :prefix "rec-")

(defn multigraph?
  "True when the graph type stores an edge multiplicity rather than a weight."
  [g] :boolean
  (typecase-strict g
    :multigraph true
    :multidigraph true
    (fn [_] false)))

(defn out-adjacency
  "The out-adjacency table: :adj for most types, :out for :multidigraph."
  [g] (rec-adjacency g))

(defn each-edge
  "Iterate over edges, reporting each edge of the graph exactly once."
  [g directed? f]
  (let [multi? (multigraph? g)
        adj (out-adjacency g)]
    (def dir? (or directed? (get g :parent)))
    (loop [[u tbl] :pairs adj]
      (loop [[v w] :pairs tbl]
        (when (or dir? (<= u v))
          (if multi?
            (loop [_ :range [0 (or w 1)]] (f u v 1))
            (f u v w)))))))

(defn q
  "Wrap a string in double quotes for DOT/XML safety."
  [s] (string "\"" (string/replace-all "\"" "\\\"" (string s)) "\""))

(defn xq
  "XML-escape a string and wrap it in double quotes (element text or an attribute)"
  [s] (string "\"" (xml-escape s) "\""))

(defn edge-colour-key
  ```Return the key used to lookup a per-edge colour for the edge u-v.

Undirected use `canonical-edge-key`, directed uses the natural ordered pair,
since (u v) and (v u) are distinct arcs.```
  [directed? u v]
  (if directed? (tuple u v) (canonical-edge-key u v)))

(defn output
  ```Return the serialized `text` for export, optionally writing to the file `:path`.```
  [opts text]
  (when-let [path (get opts :path)]
    (spit path text))
  text)

(defn without-keys
  "A copy of the flat &keys list `kvs` with the keyword options in `ks` removed."
  [kvs ks]
  (def drop @{})
  (each k ks (put drop k true))
  (def out @[])
  (var i 0)
  (while (< i (length kvs))
    (def k (kvs i))
    (unless (get drop k)
      (array/push out k)
      (array/push out (get kvs (+ i 1))))
    (+= i 2))
  out)
