# -*- mode: janet; -*-
# graphs/layout/common: constants and helpers shared by the layout algorithms

(import deft :prefix "")
(import ../util :prefix "")
(import ../record :prefix "r-")

(def _pi math/pi)

(defn _unique-edges
  "Distinct structural edges from adjacency, loops excluded."
  [g]
  (structural-edges-for g (structurally-directed? g)))

(defn _orientation
  "Signed orientation of the ordered triple (p q r)."
  [p q r]
  (let [px (p 0) py (p 1) qx (q 0) qy (q 1) rx (r 0) ry (r 1)]
    (- (* (- qx px) (- ry py)) (* (- qy py) (- rx px)))))

(defn _on-segment?
  "True when r lies on the closed segment pq."
  [p q r]
  (and (<= (min (p 0) (q 0)) (r 0) (max (p 0) (q 0)))
       (<= (min (p 1) (q 1)) (r 1) (max (p 1) (q 1)))))

(defn _segments-cross?
  "Segment intersection predicate, including endpoint contacts."
  [a b c d]
  (let [o1 (_orientation a b c)
        o2 (_orientation a b d)
        o3 (_orientation c d a)
        o4 (_orientation c d b)
        d1 (* o1 o2)
        d2 (* o3 o4)]
    (cond
      (and (< d1 0) (< d2 0)) true
      (and (= o1 0) (_on-segment? a b c)) true
      (and (= o2 0) (_on-segment? a b d)) true
      (and (= o3 0) (_on-segment? c d a)) true
      (and (= o4 0) (_on-segment? c d b)) true
      true false)))

(defn- _argmax
  "Node of `nodes` maximizing (key node). Tie broken by node-cmp (name order)."
  [nodes key]
  (reduce (fn [best u]
            (if (or (> (key u) (key best))
                    (and (= (key u) (key best))
                         (< (node-cmp u best) 0)))
              u best))
          (nodes 0)
          nodes))

(defn _tree-roots
  "Heuristic root selection by max degree node (tie break by name).
For directed graphs, prefer nodes with in-degree 0 (sources)."
  [g]
  (let [nodes (canonical-nodes (r-nodes g))
        n (length nodes)]
    (cond
      (= n 0) nil
      (= n 1) (nodes 0)
      (let [directed (structurally-directed? g)
            in-deg @{}
            out-deg @{}
            total-deg @{}]
        (each u nodes (do (put in-deg u 0)
                          (put out-deg u 0)
                          (put total-deg u 0)))
        (loop [[u tbl] :pairs (r-adjacency g)]
          (loop [[v _] :pairs tbl]
            (when (not= u v)
              (put out-deg u (+ (get out-deg u) 1))
              (put in-deg v (+ (get in-deg v) 1))
              (put total-deg u (+ (get total-deg u) 1))
              (put total-deg v (+ (get total-deg v) 1)))))
        # for directed: prefer a source (in-degree 0) with max out-degree
        (let [sources (seq [u :in nodes
                            :when (= (get in-deg u) 0)]
                           u)]
          (if (and directed (pos? (length sources)))
            (_argmax sources |(get out-deg $))
            (_argmax nodes |(get total-deg $))))))))

(defn _bfs-layers
  "BFS from root, return array of layers (each layer = array of nodes).
For directed graphs, follow outgoing edges only."
  [g root]
  (let [directed (structurally-directed? g)
        visited @{root true}
        layers @[@[root]]]
    (var frontier @[root])
    (while (> (length frontier) 0)
      (def next-frontier @[])
      (each u frontier
        (loop [[v _] :pairs (or (get (r-adjacency g) u) @{})]
          (when (and (not (get visited v))
                     (or (not directed) (get-in (r-adjacency g) [u v])))
            (put visited v true)
            (array/push next-frontier v))))
      (when (> (length next-frontier) 0)
        (array/push layers next-frontier))
      (set frontier next-frontier))
    # add any unvisited nodes (disconnected components) as final layer
    (let [remaining (seq [u :in (canonical-nodes (r-nodes g))
                          :when (not (get visited u))]
                         u)]
      (when (> (length remaining) 0)
        (array/push layers remaining)))
    layers))


(defn _rooted-tree
  ```Breadth-first spanning tree rooted at `root`.

 Returns a table with :root, :children (node -> ordered child array),
  :parent, :depth, :order (BFS order) and :unplaced (nodes unreachable from root).
   Children are sorted by `node-cmp`.
```
  [g root]
  (let [directed (structurally-directed? g)
        seen @{root true}
        parent @{root nil}
        depth @{root 0}
        children @{}
        order @[root]]
    (var qi 0)
    (while (< qi (length order))
      (def u (order qi))
      (def ch @[])
      (def nbrs (seq [[v _] :pairs (or (get (r-adjacency g) u) @{})
                      :when (and (not= u v)
                                 (or (not directed)
                                     (get-in (r-adjacency g) [u v])))]
                     v))
      (sort-with nbrs node-cmp)
      (each v nbrs
        (unless (get seen v)
          (put seen v true)
          (put parent v u)
          (put depth v (+ (get depth u) 1))
          (array/push ch v)
          (array/push order v)))
      (put children u ch)
      (++ qi))
    (def unplaced @[])
    (each u (canonical-nodes (r-nodes g))
      (unless (get seen u) (array/push unplaced u)))
    @{:root root :children children :parent parent :depth depth
      :order order :unplaced unplaced}))


(defn _dfs-leaves
  "Leaf nodes of a rooted tree in depth-first, child-order order."
  [children root]
  (def leaves @[])
  (def stack @[root])
  (while (pos? (length stack))
    (def u (array/pop stack))
    (def ch (get children u @[]))
    (if (empty? ch)
      (array/push leaves u)
      (loop [i :down [(- (length ch) 1) -1]]
        (array/push stack (ch i)))))
  leaves)


(defn _radial-project
  ```Project tree coordinates onto concentric rings.

 `x` maps each node to its depth coordinate and `y` to its cross coordinate.
  Leaves in `y` order are spread over the circle, leaving one average angular
  slot between the first and last leaf; every node keeps its subtree's wedge.
  `root` sits at the centre.

  &keys
    :width, :height   — canvas (default 10 x 8)
    :radius           — outer radius (default 0.45 * min(width, height))
    :rank-sep         — radial distance per dendrogram rank.
                        When set, replaces the :radius-derived scale.
    :leaf-count       — number of leaves, used with :leaf-gap
    :leaf-gap         — minimum chord distance between adjacent leaves,
                        expands the outer radius when the default is too tight
    :start-angle      — angle of the first leaf (default 0)
    :unplaced         — nodes to place on a ring outside the tree

 Returns the position table.
```
  [x y root opts]
  (let [width (get opts :width 10.0)
        height (get opts :height 8.0)
        cx (/ width 2)
        cy (/ height 2)
        start (get opts :start-angle 0.0)
        nodes (keys x)
        n (max 1 (length nodes))
        root-x (get x root 0.0)
        max-x (reduce (fn [m u] (max m (get x u))) root-x nodes)
        min-y (reduce (fn [m u] (min m (get y u))) math/inf nodes)
        max-y (reduce (fn [m u] (max m (get y u))) (* -1 math/inf) nodes)
        depth-span (- max-x root-x)
        rad-diff (- max-y min-y)
        rank-sep (get opts :rank-sep)
        base-radius (if (and rank-sep (number? rank-sep) (> rank-sep 0))
                      (* depth-span rank-sep)
                      (get opts :radius (* 0.45 (min width height))))
        leaf-count (get opts :leaf-count 0)
        leaf-gap (get opts :leaf-gap 0.0)
        radius (if (and (> leaf-count 1) (> leaf-gap 0))
                 (max base-radius
                      (/ leaf-gap
                         (* 2 (math/sin (/ _pi leaf-count)))))
                 base-radius)
        avg (/ (* 2 _pi) n)
        pos @{}]
    (each u nodes
      (def dist (if (> depth-span 0)
                  (* radius (/ (- (get x u) root-x) depth-span))
                  0.0))
      (def angle
        (if (> rad-diff 0)
          (+ start (* (/ (- (get y u) min-y) rad-diff)
                      (- (* 2 _pi) avg)) avg)
          start))
      (put pos u [(+ cx (* dist (math/cos angle)))
                  (+ cy (* dist (math/sin angle)))]))
    (def unplaced (get opts :unplaced @[]))
    (when (pos? (length unplaced))
      (let [m (length unplaced)
            limit (* 0.48 (min width height))
            outer (if (<= radius limit)
                    (min (* radius 1.18) limit)
                    (* radius 1.18))]
        (loop [i :range [0 m]]
          (def angle (+ start (* (/ (* 2 _pi) m) i)))
          (put pos (unplaced i) [(+ cx (* outer (math/cos angle)))
                                 (+ cy (* outer (math/sin angle)))])))
      pos)))
