# -*- mode: janet; -*-
# graphs/import/netzschleuder: Netzschleuder CSV/API importer.

(import spork/json :prefix "json/")
(import ./adjacency :prefix "a_")

(def base-url "https://networks.skewed.de")

# ==============================================================================
#  Fetching
# ==============================================================================

(defn- run-quiet [args]
  (let [out (file/open "/dev/null" :w)
        rc (os/execute args :p {:out out})]
    (file/close out)
    rc))

(defn- cleanup-dir [dir]
  (try (run-quiet ["rm" "-rf" dir]) ([_] nil)))

(defn- with-temp-dir [f]
  (let [dir (string "/tmp/snark-netzschleuder-" (os/time) "-" (math/random))]
    (os/mkdir dir)
    (let [result (try (f dir) ([e] (cleanup-dir dir) (error e)))]
      (cleanup-dir dir)
      result)))

(defn- download [url path what]
  (if (= 0 (run-quiet ["curl" "-fsSL" url "-o" path]))
    path
    (error (string "Netzschleuder " what " failed: " url))))

(defn- fetch-text [url what]
  (with-temp-dir
    (fn [dir]
      (let [path (string dir "/body")]
        (download url path what)
        (slurp path)))))

(defn- fetch-json [url]
  (let [text (fetch-text url "request")]
    (try
      (json/decode text true true)
      ([e] (error (string "Netzschleuder JSON error for " url ": " e))))))

(defn- fetch-csv [entry net]
  (let [url (string base-url "/net/" entry "/files/" net ".csv.zip")]
    (with-temp-dir
      (fn [dir]
        (let [zip (download url (string dir "/network.zip") "download")]
          (unless (= 0 (run-quiet ["unzip" "-qq" "-o" zip "-d" dir]))
            (error (string "Netzschleuder archive could not be unpacked: " url)))
          (let [member (fn [name]
                         (let [path (string dir "/" name)]
                           (when (os/stat path) (slurp path))))
                edges (member "edges.csv")
                nodes (member "nodes.csv")]
            (when (or (nil? edges) (nil? nodes))
              (error (string "Netzschleuder archive is missing edges.csv or nodes.csv: "
                             url)))
            @{:edges edges :nodes nodes}))))))

# ==============================================================================
#  CSV
# ==============================================================================

(def csv-field-pattern
  ~(choice
    (capture (sequence "\"" (any (choice "\"\"" (if-not "\"" 1))) "\""))
    (capture (any (if-not (set ",\"\r\n") 1)))))

(def csv-row-pattern
  ~(* ,csv-field-pattern (any (sequence "," ,csv-field-pattern)) -1))

(defn- unquote-field [field]
  (let [field (string/trim field)]
    (if (and (>= (length field) 2)
             (string/has-prefix? "\"" field)
             (string/has-suffix? "\"" field))
      (string/replace-all "\"\"" "\""
                          (string/slice field 1 (dec (length field))))
      field)))

(defn- parse-row [line]
  (if-let [fields (peg/match csv-row-pattern line)]
    (map unquote-field fields)
    (error (string "Netzschleuder CSV: malformed row: " line))))

(defn- parse-csv [text]
  (let [lines (filter |(not= "" (string/trim $))
                      (string/split "\n" (string/replace-all "\r" "" text)))
        rows (map parse-row lines)
        header? (and (pos? (length rows))
                     (string/has-prefix? "#" (get-in rows [0 0] "")))
        header-row (get rows 0 @[])
        header (when header?
                 (map |(string/trim (string/ascii-lower $))
                      (array/concat
                       @[(string/trim (string/slice (get header-row 0 "") 1))]
                       (slice header-row 1))))
        rows (if header? (slice rows 1) rows)]
    @{:header header :rows rows}))

(defn- col-index [header name]
  (when header (index-of name header)))

(defn- field [row i]
  (get row i ""))

(defn- index-field [row i what]
  (let [s (field row i)
        n (scan-number s)]
    (if (and n (= n (math/floor n)) (>= n 0))
      n
      (error (string "Netzschleuder CSV: invalid " what " index: " s)))))

(defn- weight-field [row i]
  (let [s (field row i)]
    (if (= s "")
      1.0
      (or (scan-number s)
          (error (string "Netzschleuder CSV: invalid edge weight: " s))))))

(defn- parse-nodes [text]
  (let [{:header header :rows rows} (parse-csv text)
        index-col (or (col-index header "index") 0)
        label-col (or (col-index header "name")
                      (col-index header "label")
                      (col-index header "id"))
        entries (map (fn [row]
                       [(index-field row index-col "node")
                        (field row label-col)])
                     rows)
        labels (reduce (fn [m [i name]] (put m i name) m) @{} entries)
        max-index (reduce (fn [m [i _]] (max m i)) -1 entries)]
    @{:count (inc max-index) :labels labels}))

(defn- parse-edges [text]
  (let [{:header header :rows rows} (parse-csv text)
        source-col (or (col-index header "source") 0)
        target-col (or (col-index header "target") 1)
        weight-col (col-index header "weight")
        edges (map (fn [row]
                     [(index-field row source-col "edge source")
                      (index-field row target-col "edge target")
                      (if weight-col (weight-field row weight-col) 1.0)])
                   rows)
        max-index (reduce (fn [m [u v _]] (max m u v)) -1 edges)]
    @{:count (if (>= max-index 0) (inc max-index) 0) :edges edges}))

# ==============================================================================
#  Graph construction
# ==============================================================================

(defn- add-neighbour!
  [neighbours u v w directed? weighted?]
  (let [item (if weighted? @[v w] v)]
    (cond
      directed? (array/push (neighbours u) item)
      (< u v) (array/push (neighbours u) item)
      (> u v) (array/push (neighbours v) (if weighted? @[u w] u))
      :else (array/push (neighbours u) (if weighted? @[u w] u)))))

(defn- graph-from-data [edges-text nodes-text opts]
  (let [edge-data (parse-edges edges-text)
        node-data (if (and nodes-text (not= "" (string/trim nodes-text)))
                    (parse-nodes nodes-text)
                    @{:count 0 :labels @{}})
        n (max (edge-data :count) (node-data :count))
        directed? (get opts :directed false)
        weighted? (get opts :weighted false)
        multi? (get opts :multigraph false)
        default-labels (map string (range n))
        file-labels (if (get opts :node-labels false)
                      (reduce
                        (fn [labels [i name]]
                          (if (and (< i n) (not= "" name))
                            (do (put labels i name) labels)
                            labels))
                        default-labels
                        (pairs (node-data :labels)))
                      default-labels)
        labels (or (get opts :labels) file-labels)
        neighbours (reduce
                     (fn [adj [u v w]]
                       (when (or (>= u n) (>= v n))
                         (error (string
                                 "Netzschleuder CSV: edge endpoint outside node range: "
                                 u " " v)))
                       (add-neighbour! adj u v w directed? weighted?)
                       adj)
                     (map (fn [_] @[]) (range n))
                     (edge-data :edges))]
    (a_graph-from-adjacency-list neighbours
                                 :directed directed?
                                 :weighted weighted?
                                 :multigraph multi?
                                 :labels labels)))

# ==============================================================================
#  Public API
# ==============================================================================

(defn graph-from-netzschleuder-csv
  ```Build a graph from Netzschleuder CSV text.

 `edges-text` is the contents of edges.csv files and `nodes-text` the contents
 of nodes.csv. The node file is used for :node-labels and isolated nodes. It may
 be nil or empty.

 Options
   :directed (default false)
   :weighted (default false)
   :multigraph (default false)
   :labels (node label array)
   :node-labels (use the node file's name/label/id column if present)

 Returns a graph.
```
  [edges-text nodes-text & args]
  (graph-from-data edges-text nodes-text (table ;args)))

(defn- analyses-for [info net]
  (let [analyses (get info :analyses)]
    (if (and (table? analyses) (has-key? analyses net))
      (get analyses net)
      analyses)))

(defn- entry-directed? [info net opts]
  (let [given (get opts :directed)]
    (if (nil? given)
      (get (analyses-for info net) :is_directed false)
      given)))

(defn- split-entry [entry]
  (let [slash (string/find "/" entry)]
    (if slash
      @[(string/slice entry 0 slash) (string/slice entry (inc slash))]
      @[entry nil])))

(defn- entry-net [entry-name info opts slash-net]
  (let [nets (or (get info :nets) @[])
        net (or (get opts :net)
                slash-net
                (when (= 1 (length nets)) (nets 0)))]
    (cond
      (nil? net)
      (error (string "Netzschleuder entry '" entry-name
                     "' has multiple networks; pass :net one of: "
                     (string/join nets ", ")))

      (nil? (index-of net nets))
      (error (string "Netzschleuder entry '" entry-name
                     "' has no network '" net "'. Available: "
                     (string/join nets ", ")))

      :else net)))

(defn import-netzschleuder
  ```Import a Netzschleuder graph by `entry` name.

 Fetches the entry record and the csv.zip network file vith curl.
 Entries with several networks need a :net, or an entry/net name.

 Options
   :net (network name for multi-network entries)
   :directed (default: the entry's is_directed flag)
   :weighted (default false)
   :multigraph (default false)
   :labels (node label array)
   :node-labels (use the node file's name/label/id column if present)

 Returns a graph.
```
  [entry & args]
  (let [opts (table ;args)
        [entry-name slash-net] (split-entry entry)
        info (fetch-json (string base-url "/api/net/" entry-name))
        net (entry-net entry-name info opts slash-net)
        opts (merge opts @{:directed (entry-directed? info net opts)})
        files (fetch-csv entry-name net)]
    (graph-from-data (files :edges) (files :nodes) opts)))
