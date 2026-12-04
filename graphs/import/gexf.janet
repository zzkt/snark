# -*- mode: janet; -*-
# graphs/import/gexf: Small GEXF XML graph importer.

(import ../util :prefix "")
(import ../multigraph :prefix "mg_")
(import ../record :prefix "pr-")
(import ./adjacency :prefix "a_")

(defn- tags
  ```Every `<name ...>` element in `text`, as a substring.```
  [text name]
  (let [out @[]
        open (string "<" name)]
    (var i 0)
    (def n (length text))
    (while (< i n)
      (def at (string/find open text i))
      (if (nil? at) (break) (do
        (def gt (string/find ">" text at))
        (if (nil? gt)
          (break)
          (array/push out (string/slice text at (inc gt))))
        (set i (inc at)))))
    out))

(defn- attr
  "Value of attribute `name` in a single element, or nil.

  The value is XML-unescaped. GEXF written by to-gexf escapes `&` and `<`,
  so reading the raw text would hand back `a&amp;b` as a node name and
  export -> import would not round-trip."
  [tag name]
  (let [key (string name "=\"")
        at (string/find key tag)]
    (if (nil? at)
      nil
      (let [start (+ at (length key))
            close (string/find "\"" tag start)]
        (if (nil? close) nil (xml-unescape (string/slice tag start close)))))))

(defn- elements
  ```Full text of every `<name ...>...</name>` element, children included.

`tags` returns only the opening tag, which is enough for `id`, `source`,
`target` and `weight` because those are attributes. It is not enough for
`<attvalues>`, which is a child element, so this walks to the matching close
tag. Self-closing elements like `<node id="a"/>` are returned whole.

The character after the name is checked, because `<node` is a prefix of
`<nodes>`: matching the name alone made the enclosing container come back as
an element too. That was harmless for `tags`, whose callers just found no
`id` in `<nodes>`, but here it duplicated every node.```
  [text name]
  (let [out @[]
        open (string "<" name)
        close (string "</" name ">")
        nlen (length name)]
    (var i 0)
    (def n (length text))
    (while (< i n)
      (def at (string/find open text i))
      (if (nil? at) (break))
      # the name must end here: space, tab, newline, `>` or `/`
      (def after (get text (+ at 1 nlen)))
      (if (or (= after 32) (= after 9) (= after 10) (= after 62) (= after 47))
        (do
          (def gt (string/find ">" text at))
          (if (nil? gt)
            (break)
            (do
              (def stop (if (= (get text (- gt 1)) 47)
                           # self-closing: include the `>`
                           (inc gt)
                           (let [ce (string/find close text gt)]
                             (if (nil? ce) n (+ ce (length close))))))
              (array/push out (string/slice text at stop))
              (set i (inc at)))))
        (set i (inc at))))
    out))


(defn- attvalues
  "Parse the `<attvalues>` children of one element into a table.

  Gephi stores arbitrary node and edge attributes as
  `<attvalue for=\"key\" value=\"v\"/>`, which is the only place in a GEXF
  document that user data can live."
  [element]
  (def av (tags element "attvalue"))
  (if (empty? av)
    @{}
    (do
      (def out @{})
      (each t av
        (def k (attr t "for"))
        (def v (attr t "value"))
        (when k (put out k (if v v ""))))
      out)))


(defn- element-text
  "Inner text of the first `<name ...>...</name>` element, XML-unescaped."
  [text name]
  (let [open (string "<" name)
        close (string "</" name ">")
        at (string/find open text)]
    (if (nil? at)
      nil
      (do
        (def gt (string/find ">" text at))
        (if (nil? gt)
          nil
          (do
            (def self-closing (= (get text (- gt 1)) 47))
            (if (or self-closing (= (get text (inc gt)) 47))
              nil
              (let [ce (string/find close text gt)]
                (when ce
                  (xml-unescape (string/trim (string/slice text (inc gt) ce))))))))))))


(defn- graph-meta
  """Contents of the document's `<meta>` element as a table.

Gephi puts lastmodifieddate, creator, keywords, description and version in
here. to-gexf writes the graph name into <description>, which is the
conventional place for it, so that is surfaced as :name rather than
:description.

`<keywords>` is a space-separated list, so it is split into an array."""
  [text]
  (def meta-tag (first (elements text "meta")))
  (if (nil? meta-tag)
    @{}
    (do
      (def out @{})
      # Keys are keywords: the meta element names are fixed identifiers in
      # the GEXF schema, not arbitrary user data, so unlike attvalues they
      # are safe to keywordise. Keeping description as :name rather than
      # :description is what to-gexf writes there.
      (each [k v]
        [[:name (element-text meta-tag "description")]
         [:creator (element-text meta-tag "creator")]
         # GEXF 1.3 makes lastmodifieddate a child element; 1.2 used an
         # attribute on <meta>, so accept either
         [:lastmodifieddate (or (element-text meta-tag "lastmodifieddate")
                                (attr meta-tag "lastmodifieddate"))]
         [:version (element-text meta-tag "version")]
         [:keywords (element-text meta-tag "keywords")]]
        (when v
          (put out k (if (= k :keywords)
                        (filter (fn [w] (not= w "")) (string/split " " v))
                        v))))
      out)))

(defn- graph-directedness
  "Directedness declared by the file's `<graph>` element, or nil.

  to-gexf writes `defaultedgetype=\"directed\"` or `\"undirected\"`, so the
  information is sitting in the file; a real Gephi export may omit it, in
  which case the caller decides."
  [text]
  (def graph-tag (first (tags text "graph")))
  (when graph-tag
    (def t (attr graph-tag "defaultedgetype"))
    (when t (string/ascii-lower t))))


(defn- multigraph-from-edges
  "Build a :multigraph or :multidigraph from [source target weight] edges.

  Weights are not carried across. A multigraph stores one integer count
  per pair, and `multigraph-add-edge` takes no weight argument, so a file
  with `a -> b` weight 1 and `a -> b` weight 5 can only come back as two
  unit edges. Representing that needs a weighted multigraph, which does
  not exist yet; keeping the multiplicity is strictly better than
  collapsing the pair into one edge, which is what the matrix path did."
  [directed? labels edges]
  (let [g (if directed?
            (mg_make-multidigraph @{})
            (mg_make-multigraph @{}))
        add-node (if directed? mg_multidigraph-add-node mg_multigraph-add-node)
        add-edge (if directed? mg_multidigraph-add-edge mg_multigraph-add-edge)]
    (each l labels (add-node g l))
    # edges arrive as indices into labels, as they do for the matrix path
    (each edge edges (add-edge g (labels (edge 0)) (labels (edge 1))))
    g))


(defn graph-from-gexf
  ```Import node and edge declarations from GEXF XML.

Options;
  :directed   -- override the file's `defaultedgetype`
  :weighted   -- keep edge weights (default true, since GEXF weights are a
                 core field and to-gexf always writes one)
  :labels     -- node names, overriding the ones in the file
  :multigraph -- true to always build a multigraph, false to never,
                 absent (the default) to decide from the file
  :meta       -- true to return a second value: a table of the document's
                 <meta> element, so `:name` is the graph name to-gexf wrote

:directed defaults to the file's own `defaultedgetype`, so an export ->
import round trip keeps its direction. Reading only the caller's option
instead meant a digraph came back undirected, which silently merged a->b
with b->a and dropped the weights along with it.

:multigraph is detected by looking for an ordered (source, target) pair
listed twice, and such a file comes back as a :multidigraph or
:multigraph so the parallel edges survive. An adjacency matrix cannot
represent them -- the second write to a cell overwrote the first, so a
file with two edges between a and b silently lost one. Note that a
multigraph result carries no weights, see multigraph-from-edges.
```
  [text & args]
  (let [opts (table ;args)
        declared (graph-directedness text)
        # absent is nil, which is distinguishable from an explicit :directed
        # false, so the caller's choice always wins when they made one
        given (get opts :directed)
        directed? (if (nil? given)
                    (and declared (= declared "directed"))
                    given)
        want-mg (get opts :multigraph)
        labels @[]
        index @{}
        node-data @{}
        edge-data @{}
        edges @[]]
    (each tag (elements text "node")
      (def id (attr tag "id"))
      (when id
        (put index id (length labels))
        (array/push labels id)
        # the node-data a record already carries; there is a real field for
        # it on every graph type, unlike edge attributes
        (def data (attvalues tag))
        (unless (empty? data) (put node-data id data))))
    (each tag (elements text "edge")
      (def source (attr tag "source"))
      (def target (attr tag "target"))
      (def weight (attr tag "weight"))
      # note: node index 0 is a valid index, so test against nil explicitly
      (when (and source target
                 (not (nil? (get index source)))
                 (not (nil? (get index target))))
        (array/push edges [(get index source) (get index target)
                          (if weight (scan-number weight) 1)])
        # edge attributes now have a home, so read them into edge-data keyed
        # the same way the graph stores it (canonical when undirected)
        (def data (attvalues tag))
        (when (and (table? data) (not (empty? data)))
          (put edge-data (pr-edge-key directed? source target) data))))
    (def multi? (if (nil? want-mg)
                  (duplicate-pairs? edges)
                  want-mg))
    # A multigraph stores a count per pair and has nowhere to put a weight, so
    # weights cannot survive one. When the caller ASKS for both, that is worth
    # an error rather than a quiet downgrade: graph-from-adjacency-list already
    # refuses the same combination, and two importers disagreeing about it
    # would be the more confusing outcome of all. The default still works,
    # because :weighted defaults to true and a file with parallel edges would
    # otherwise fail on every read; that case is documented on
    # multigraph-from-edges instead.
    (when (and multi? (= (get opts :weighted) true))
      (error (string "graph-from-gexf: :multigraph with :weighted true is not "
                     "supported, because a weighted multigraph does not exist. "
                     "Pass :weighted false, or accept unit weights on the "
                     "parallel edges.")))
    (def attach
      (fn [g]
        (each k (keys node-data) (put (g :node-data) k (get node-data k)))
        (each k (keys edge-data) (put (g :edge-data) k (get edge-data k)))
        g))
    # :labels renames the nodes. It is applied here, after `index` and `edges`
    # are built, because both refer to nodes POSITIONALLY: `index` maps a file
    # id to a position and `edges` holds positions, so replacing the names in
    # `labels` relabels every endpoint without either having to be rewritten.
    (def given-labels (get opts :labels))
    (when (and (not (nil? given-labels))
               (not= (length given-labels) (length labels)))
      (error (string "graph-from-gexf :labels: expected "
                     (length labels) " names, got " (length given-labels))))
    (def use-labels (if (nil? given-labels) labels given-labels))
    (def built
      (if multi?
      (attach (multigraph-from-edges directed? use-labels edges))
      (let [g (do
                (def n (length use-labels))
                (def matrix (seq [i :in (range n)]
                              (seq [j :in (range n)] 0)))
                (each edge edges
                  (put (get matrix (edge 0)) (edge 1) (edge 2)))
                (a_graph-from-adjacency-matrix matrix
                                               :directed directed?
                                               :weighted (get opts :weighted true)
                                               :labels use-labels))]
        (attach g))))
    (if (get opts :meta false)
      [built (graph-meta text)]
      built)))


(defn import-gexf
  [path & args]
  (graph-from-gexf (slurp path) ;args))
