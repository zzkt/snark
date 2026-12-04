# -*- mode: janet; -*-
# test/import-netzschleuder: Netzschleuder CSV and API importer tests

(import ./helper :prefix "")
(import ../graphs :prefix "")
(import ../graphs/util :prefix "")

# ==============================================================================
#  Fixtures
# ==============================================================================

(def EDGES-TEXT
  ```# source, target, weight
0,1,2.5
1,2,1
2,0,3
3,0,4
```)

(def NODES-TEXT
  ```# index, name
0,"alpha, one"
1,beta
2,gamma
3,delta
4,isolated
```)

(defn sorted-nodes [g]
  (string/join (sort (map string (nodes g))) ","))

# ==============================================================================
#  offline CSV
# ==============================================================================

(print "\n* import: Netzschleuder CSV")

(def nz (graph-from-netzschleuder-csv EDGES-TEXT NODES-TEXT))
(cassert-eq "netzschleuder: nodes come from nodes.csv, including isolates"
            (node-count nz) 5)
(cassert-eq "netzschleuder: undirected edges are deduplicated"
            (edge-count nz) 4)
(cassert-eq "netzschleuder: default labels are indices"
            (sorted-nodes nz) "0,1,2,3,4")
(cassert-eq "netzschleuder: an undirected edge is stored both ways"
            (string (get (get (nz :adj) "0") "1") "|"
                    (get (get (nz :adj) "1") "0"))
            "true|true")

(def nzw (graph-from-netzschleuder-csv EDGES-TEXT NODES-TEXT :weighted true))
(cassert-eq "netzschleuder: :weighted keeps the weight column"
            (edge-weight nzw "0" "1") 2.5)

(def nzd (graph-from-netzschleuder-csv EDGES-TEXT NODES-TEXT :directed true))
(cassert-eq "netzschleuder: :directed keeps one-way edges"
            (string (get (get (nzd :adj) "0") "1") "|"
                    (get (get (nzd :adj) "1") "0"))
            "1|")
(cassert-eq "netzschleuder: directed node count still comes from nodes.csv"
            (node-count nzd) 5)

(def nzl (graph-from-netzschleuder-csv EDGES-TEXT NODES-TEXT :node-labels true))
(cassert-eq "netzschleuder: :node-labels uses quoted names"
            (sorted-nodes nzl) "alpha, one,beta,delta,gamma,isolated")

(def nzo (graph-from-netzschleuder-csv EDGES-TEXT NODES-TEXT
                                       :labels @["a" "b" "c" "d" "e"]))
(cassert-eq "netzschleuder: :labels overrides every node name"
            (sorted-nodes nzo) "a,b,c,d,e")

(def QUOTED-NODES
  ```# index, name
0,"a""b"
1,c
```)

(def quoted-g (graph-from-netzschleuder-csv "# source, target\n0,1\n"
                                            QUOTED-NODES :node-labels true))

(cassert-eq "netzschleuder: PEG unescapes doubled quotes"
            (not= nil (index-of "a\"b" (nodes quoted-g))) true)

# A repeated edge is a parallel edge on request, and one edge otherwise.
(def EDGES-PAR
  ```# source, target
0,1
0,1
```)
(def NODES-PAR
  ```# index
0
1
```)

(cassert-eq "netzschleuder: repeated edges collapse by default"
            (edge-count (graph-from-netzschleuder-csv EDGES-PAR NODES-PAR)) 1)

(cassert-eq "netzschleuder: :multigraph keeps parallel edges"
            (edge-count (graph-from-netzschleuder-csv EDGES-PAR NODES-PAR
                                                      :multigraph true)) 2)

(cassert-err "netzschleuder: :weighted with :multigraph is rejected"
             (graph-from-netzschleuder-csv EDGES-PAR NODES-PAR
                                           :weighted true :multigraph true))

(cassert-err "netzschleuder: a malformed quoted row raises"
             (graph-from-netzschleuder-csv
              "# source, target\n0,\"unterminated\n" ""))


# ==============================================================================
#  Online API
# ==============================================================================

(def LIVE-URL "https://networks.skewed.de/api/net/7th_graders")
(def devnull (file/open "/dev/null" :w))

(defn network-available? []
  (try
    (= 0 (os/execute ["curl" "-fsS" "-m" "20" "-o" "/dev/null" LIVE-URL]
                     :p {:out devnull}))
    ([_] false)))

(print "\n* import: Netzschleuder (live)")

(if (network-available?)
  (do
    (def graders (import-netzschleuder "7th_graders" :multigraph true))
    (cassert-eq "netzschleuder live: node count from nodes.csv"
                (node-count graders) 29)
    (cassert-eq "netzschleuder live: multilayer edges survive as a multigraph"
                (edge-count graders) 740)
    (cassert-eq "netzschleuder live: is_directed is read from the entry record"
                (directed? graders) true)

    (def fungal (import-netzschleuder
                 "fungal_networks/Pp_M_Tokyo_U_N_26h_7" :weighted true))
    (cassert-eq "netzschleuder live: entry/net selects a multi-network entry"
                (node-count fungal) 192)
    (cassert-eq "netzschleuder live: multi-network edge count"
                (edge-count fungal) 307)
    (cassert-eq "netzschleuder live: weight is kept on request"
                (not= nil (edge-weight fungal "0" "38")) true))
  (print "  - netzschleuder live: skipped, networks.skewed.de is not reachable"))

(print-results)
