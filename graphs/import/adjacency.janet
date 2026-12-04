# -*- mode: janet; -*-
# graphs/import/adjacency: Convert adjacency representations to graph records.

(import deft :prefix "")
(import ../simple-graph :prefix "_sg_")
(import ../digraph :prefix "_dg_")
(import ../weighted-graph :prefix "wxyz_")
(import ../multigraph :prefix "_mg_")

(defn- opts-table [args]
  (table ;args))

(defn- node-labels [n labels]
  (if labels
    (do
      (when (not= (length labels) n)
        (error (string "adjacency labels: expected " n " labels")))
      labels)
    (map string (range n))))

# The :multigraph and :multidigraph types are unweighted
(defn- check-types [weighted? multi?]
  (when (and weighted? multi?)
    (error
     (string "adjacency import: :multigraph with :weighted is not supported."))))

(defn- new-graph [directed? weighted? multi?]
  (check-types weighted? multi?)
  (cond
    multi? (if directed?
             (_mg_make-multidigraph @{})
             (_mg_make-multigraph @{}))
    weighted? (if directed?
                (_dg_make-digraph @[] @{})
                (wxyz_make-weighted-graph))
    directed? (_dg_make-digraph @[] @{})
    (_sg_make-graph @{})))

(defn- add-node! [g u directed? weighted? multi?]
  (cond
    multi? (if directed?
             (_mg_multidigraph-add-node g u)
             (_mg_multigraph-add-node g u))
    weighted? (if directed?
                (_dg_digraph-add-node g u)
                (wxyz_weighted-graph-add-node g u))
    directed? (_dg_digraph-add-node g u)
    (_sg_graph-add-node g u)))

(defn- add-edge! [g u v weight directed? weighted? multi?]
  (cond
    multi? (if directed?
             (_mg_multidigraph-add-edge g u v)
             (_mg_multigraph-add-edge g u v))
    weighted? (if directed?
                (_dg_digraph-add-edge g u v weight)
                (wxyz_weighted-graph-add-edge g u v weight))
    directed? (_dg_digraph-add-edge g u v 1)
    (_sg_graph-add-edge g u v)))


(define graph-from-adjacency-list
  ```Build a graph from an array of neighbour-index arrays.

Each neighbour is an index. When `:weighted`, each neighbour is `[index weight]`

Options  :directed (default false)
         :weighted (default false)
         :multigraph (default false)
         :labels (default nil)

`:multigraph` builds a :multigraph, or a :multidigraph with `:directed` with
parallel entries in `neighbours`.
```
  [neighbours & args]
  (let [opts (opts-table args)
        directed? (get opts :directed false)
        weighted? (get opts :weighted false)
        n (length neighbours)
        labels (node-labels n (get opts :labels))
        multi? (get opts :multigraph false)
        g (new-graph directed? weighted? multi?)]
    (each u labels (add-node! g u directed? weighted? multi?))
    (loop [i :range [0 n]]
      (each item (get neighbours i)
        (def [v weight]
          (if (and weighted? (or (array? item) (tuple? item)))
            item
            [item 1]))
        (unless (and (and (number? v)
                          (= v (math/floor v)))
                     (>= v 0) (< v n))
          (error (string "adjacency list neighbour index out of range: " v)))
        (unless (and multi? (not directed?) (> i v))
          (add-edge! g (labels i) (labels v) weight directed? weighted? multi?))))
    g))


(defn- _text-tokens
  "Whitespace/comma separated tokens from `line`, or nil for blank or comment."
  [line]
  (def t (string/trim line))
  (when (and (not= t "")
             (not (string/has-prefix? "#" t))
             (not (string/has-prefix? "//" t)))
    (def t (string/replace-all "\t" " " t))
    (def t (string/replace-all "," " " t))
    (filter |(not= "" $) (string/split " " t))))

(defn- _text-node
  "A node label from one `token` where :numeric parses integer tokens."
  [token numeric?]
  (if numeric?
    (let [n (scan-number token)]
      (if (and n (= n (math/floor n))) n token))
    token))

(define graph-from-adjacency-text
  ```Build a graph from a whitespace-separated edge list.

 Each non-blank, non-comment line has the format `u v` or `u v weight`.
 Commas and tabs are accepted as separators, `\#` and `//`  for comment lines.
 Node labels are the tokens as strings unless `:numeric` is set, in which case
 integer tokens become numbers.

 Options  :directed (default false)
          :weighted (default :auto, weighted if any line has three fields)
          :multigraph (default false)
          :numeric (default false)
```
  [text & args]
  (let [opts (opts-table args)
        directed? (get opts :directed false)
        weighted-opt (get opts :weighted :auto)
        multi? (get opts :multigraph false)
        numeric? (get opts :numeric false)
        lines (string/split "\n" (string text))
        records @[]
        node-order @[]
        seen @{}]
    (var any-weight? false)
    (loop [ln :range [0 (length lines)]]
      (def toks (_text-tokens (lines ln)))
      (when toks
        (when (< (length toks) 2)
          (error (string "adjacency text: line " (inc ln)
                         ": expected 'u v [weight]'")))
        (def u (_text-node (toks 0) numeric?))
        (def v (_text-node (toks 1) numeric?))
        (def weight (when (>= (length toks) 3) (scan-number (toks 2))))
        (when (and (>= (length toks) 3) (nil? weight))
          (error (string "adjacency text: line " (inc ln)
                         ": weight is not a number: " (toks 2))))
        (each x (array u v)
          (unless (get seen x)
            (put seen x true)
            (array/push node-order x)))
        (when weight (set any-weight? true))
        (array/push records @[u v weight])))
    (def weighted? (if (= weighted-opt :auto) any-weight? (truthy? weighted-opt)))
    (def g (new-graph directed? weighted? multi?))
    (each u node-order (add-node! g u directed? weighted? multi?))
    (each [u v w] records
      (add-edge! g u v (if weighted? (or w 1.0) 1)
                 directed? weighted? multi?))
    g))

(define import-adjacency
  "Read an adjacency/edge-list text file at `path` and return a graph.
 Extra options are passed to `graph-from-adjacency-text`."
  [path & args]
  (graph-from-adjacency-text (string (slurp path)) ;args))

(define graph-from-adjacency-matrix
  ```Build a graph from a square array-of-arrays.

 Nonzero entries create edges, numeric nonzero values become weights if `:weighted`.

 Options  :directed (default false)
          :weighted (default false)
          :multigraph (default false)
          :labels (default nil)

 `:multigraph` builds a :multigraph, or a :multidigraph with `:directed` with
 parallel entries in `neighbours`.
```
  [matrix & args] :any-graph
  (let [opts (opts-table args)
        directed? (get opts :directed false)
        weighted? (get opts :weighted false)
        n (length matrix)
        labels (node-labels n (get opts :labels))
        multi? (get opts :multigraph false)
        g (new-graph directed? weighted? multi?)]
    (each row matrix
      (when (not= (length row) n)
        (error "adjacency matrix must be square")))
    (each u labels (add-node! g u directed? weighted? multi?))
    (loop [i :range [0 n]]
      (loop [j :range [0 n]]
        (when (or directed? (<= i j) (= (get (get matrix j) i) 0))
        (def value (get (get matrix i) j))
        (def present? (and (not= value false)
                           (not= value 0)
                           (not= value nil)))
        (when present?
          (add-edge! g (labels i) (labels j)
                     (if weighted? value 1)
                     directed? weighted? multi?)))))
    g))
