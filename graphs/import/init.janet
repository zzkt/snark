# -*- mode: janet; -*-
# graphs/import: Various graph importers.

(import ./netzschleuder :prefix "inz_")
(import ./adjacency :prefix "ia_")
(import ./gexf :prefix "ig_")
(import ./dot :prefix "id_")
(import ./hog :prefix "ih_")

(def graph-from-adjacency-list ia_graph-from-adjacency-list)
(def graph-from-adjacency-text ia_graph-from-adjacency-text)
(def graph-from-adjacency-matrix ia_graph-from-adjacency-matrix)
(def graph-from-dot id_graph-from-dot)
(def graph-from-gexf ig_graph-from-gexf)
(def graph-from-hog-json ih_graph-from-hog-json)
(def graph-from-netzschleuder-csv inz_graph-from-netzschleuder-csv)
(def import-adjacency ia_import-adjacency)
(def import-dot id_import-dot)
(def import-gexf ig_import-gexf)
(def import-hog ih_import-hog)
(def import-netzschleuder inz_import-netzschleuder)


(defn import-file
  ```Import a graph from `path`, choosing the reader from its extension.

Recognises `.dot`, `.gexf`, and edge-list text files (`.txt`, `.adj`,
`.adjlist`, `.edgelist`, `.edges`), and raises an error on anything else rather
than returning an empty graph. Any extra `args` are forwarded to the reader;
`:weighted`, `:directed`, `:labels` and `:multigraph` work as expected.
```
  [path & args]
  (cond
    (string/has-suffix? ".dot" path) (import-dot path ;args)
    (string/has-suffix? ".gexf" path) (import-gexf path ;args)
    (or (string/has-suffix? ".txt" path)
        (string/has-suffix? ".adj" path)
        (string/has-suffix? ".adjlist" path)
        (string/has-suffix? ".edgelist" path)
        (string/has-suffix? ".edges" path)) (import-adjacency path ;args)
    (error (string "import-file: unsupported graph import format for " path))))
