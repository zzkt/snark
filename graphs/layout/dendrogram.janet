# -*- mode: janet; -*-
# graphs/layout/dendrogram: radial dendrogram (all leaves on the outer ring)

#  A radial dendrogram layout. Leaves are placed on one rank, parents are pulled
#  toward the outermost rank their children allow, and sibling leaves keep a
#  fixed separation. The resulting coordinates are projected onto concentric
#  rings with each subtree a wedge, and all leaves on the same outer circle.

(import deft :prefix "")
(import ../types :prefix "")
(import ../util :prefix "")
(import ./common :prefix "")
(import ../record :prefix "r-")

(defn- _dendrogram-coords
  "Rectilinear dendrogram frame: :x depth rank, :y cross position."
  [hier opts]
  (let [root (hier :root)
        order (hier :order)
        children (hier :children)
        depth (hier :depth)
        parent (hier :parent)
        max-depth (reduce (fn [m u] (max m (get depth u))) 0 order)
        drawing @{}
        x @{}
        y @{}
        node-sep (get opts :node-sep 1.0)
        sub-tree-sep (get opts :sub-tree-sep 0.5)]
    # drawing depth, deepest rank for leaves (reverse BFS is post-order)
    (loop [i :down [(- (length order) 1) -1]]
      (def u (order i))
      (def ch (get children u @[]))
      (put drawing u
           (if (empty? ch)
             max-depth
             (dec (reduce (fn [m c] (min m (get drawing c))) math/inf ch)))))
    (each u order (put x u (* 1.0 (get drawing u))))
    # leaf order and separation
    (var prev nil)
    (var leaf-y 0.0)
    (each u (_dfs-leaves children root)
      (when prev
        (+= leaf-y node-sep)
        (when (not= (get parent prev) (get parent u))
          (+= leaf-y sub-tree-sep)))
      (put y u leaf-y)
      (set prev u))
    # place parent between its first and last child
    (loop [i :down [(- (length order) 1) -1]]
      (def u (order i))
      (def ch (get children u @[]))
      (when (pos? (length ch))
        (put y u (/ (+ (get y (ch 0))
                       (get y (ch (- (length ch) 1))))
                    2))))
    @{:x x :y y}))

# ==============================================================================
#  Radial dendrogram layout
# ==============================================================================

(define layout-radial-dendrogram
  ```Radial dendrogram with every leaf on the outermost ring.

  Builds a BFS spanning tree from :root (or a degree heuristic) and lays it
  out as a dendrogram; all leaves share one rank, internal nodes sits at the
  closest rank its children allow, and every parent is centred over its subtree.
  The rank/cross coordinates are then wrapped onto concentric circles.
  Nodes the root cannot reach are placed on a slightly larger outer ring.

  Good for hierarchical clusters and taxonomies where leaves are the data and
  internal nodes are only junctions.

  &keys
    :root          — centre node (default: uses degree heuristic)
    :width         — canvas width  (default 10.0)
    :height        — canvas height (default 10.0)
    :radius        — outermost ring radius (default 0.45 * min(width, height))
    :rank-sep      — radial distance per dendrogram rank.
                     When set, it replaces the :radius-derived scale.
    :leaf-gap      — minimum chord distance between adjacent leaves,
                     expands radius if many leaves would otherwise crowd.
    :start-angle   — angle of the first leaf in radians (default 0.0)
    :node-sep      — separation between sibling leaves (default 1.0)
    :sub-tree-sep  — extra separation between different parents (default 0.5)

  Returns {:pos {node [x y]} :eligible true :root node :radial true}
```
  [g :weighted & keys] :table
  (let [opts (table ;keys)
        nodes (canonical-nodes (r-nodes g))
        n (length nodes)]
    (cond
      (<= n 0) @{:pos @{} :eligible true :radial true}
      (= n 1) (let [width (get opts :width 10.0)
                    height (get opts :height 10.0)]
                @{:pos @{(nodes 0) [(/ width 2) (/ height 2)]}
                  :eligible true :root (nodes 0) :radial true})
      (let [root (get opts :root (_tree-roots g))
            hier (_rooted-tree g root)
            coords (_dendrogram-coords hier opts)
            leaf-count (length (_dfs-leaves (hier :children) root))
            pos (_radial-project
                  (coords :x) (coords :y) root
                  (merge opts @{:unplaced (hier :unplaced)
                                :leaf-count leaf-count}))]
        @{:pos pos :eligible true :root root :radial true}))))
