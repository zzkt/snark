# -*- mode: janet; -*-
# graphs/layout/radial: concentric ring layout around a root

(import deft :prefix "")
(import ../types :prefix "")
(import ../util :prefix "")
(import ./common :prefix "")
(import ../record :prefix "r-")

# ==============================================================================
#  Overlap prevention
# ==============================================================================

(defn- _ring-radii
  "Distance of every positioned node from the centre `root`."
  [pos root]
  (def c (get pos root))
  (def radii @{})
  (eachp [u p] pos
    (put radii u (math/hypot (- (p 0) (c 0)) (- (p 1) (c 1)))))
  radii)

(defn- _prevent-ring-overlap
  ```Push overlapping nodes apart within their ring.

  Each ring is separated by :spacing, and pairs on the same ring repel.
  When :strict-radial is true (default) a node's displacement is projected onto
  the ring tangent and the node radius is fixed (i.e. slides around the ring)
  When :strict-radial is false the node can also move radially (i.e. move inward
  or outward from a crowded ring).
```
  [pos root opts]
  (let [width (get opts :width 10.0)
        height (get opts :height 8.0)
        max-iter (get opts :max-prevent-overlap-iterations 200)
        node-size (get opts :node-size 1.0)
        spacing (get opts :node-spacing 0.0)
        strict (get opts :strict-radial true)
        centre (get pos root)
        cx (centre 0)
        cy (centre 1)
        radii (_ring-radii pos root)
        nodes (sort-with (keys pos) node-cmp)
        n (length nodes)
        k (/ n 4.5)
        min-dist (+ node-size spacing)
        max-step (/ (max width height) 80)
        disp @{}]
    # No overlap when the collision diameter is zero.
    (when (> min-dist 0)
      (loop [iter :range [0 max-iter]]
        (each u nodes (put disp u @[0.0 0.0]))
        # only neighbours are compared not every same-ring pair
        (def grid @{})
        (loop [i :range [0 n]]
          (def p (pos (nodes i)))
          (def gx (math/floor (/ (p 0) min-dist)))
          (def gy (math/floor (/ (p 1) min-dist)))
          (def col (or (get grid gx)
                       (let [c @{}] (put grid gx c) c)))
          (def bucket (or (get col gy)
                          (let [b @[]] (put col gy b) b)))
          (array/push bucket i))
        # repulsion between pairs
        (loop [i :range [0 n]]
          (def u (nodes i))
          (def ru (radii u))
          (when (> ru 1e-9)
            (def pu (pos u))
            (def gx (math/floor (/ (pu 0) min-dist)))
            (def gy (math/floor (/ (pu 1) min-dist)))
            (loop [ox :range [-1 2]]
              (def col (get grid (+ gx ox)))
              (when col
                (loop [oy :range [-1 2]]
                  (def bucket (get col (+ gy oy)))
                  (when bucket
                    (each j bucket
                      (when (> j i)
                        (def v (nodes j))
                        (def rv (radii v))
                        (when (and (> rv 1e-9)
                                   (< (math/abs (- ru rv)) 1e-9))
                          (def pv (pos v))
                          (var dx (- (pu 0) (pv 0)))
                          (var dy (- (pu 1) (pv 1)))
                          (var dist (math/hypot dx dy))
                          (when (< dist 1e-9)
                            (set dist 1.0)
                            (set dx 0.01)
                            (set dy 0.01))
                          (when (< dist min-dist)
                            (def common (/ (* k k) dist))
                            (def ax (* (/ dx dist) common))
                            (def ay (* (/ dy dist) common))
                            (def du (disp u))
                            (def dv (disp v))
                            (put du 0 (+ (du 0) ax))
                            (put du 1 (+ (du 1) ay))
                            (put dv 0 (- (dv 0) ax))
                            (put dv 1 (- (dv 1) ay))))))))))))
        # limited move. strict radial keeps each node on its own ring
        (var total 0.0)
        (var moved 0)
        (each u nodes
          (unless (= u root)
            (def d (disp u))
            (var dx (d 0))
            (var dy (d 1))
            (def pu (pos u))
            (var rx (- (pu 0) cx))
            (var ry (- (pu 1) cy))
            (def rl (math/hypot rx ry))
            (when (and strict (> rl 1e-9))
              # keep only the tangential displacement
              (def tx (/ (- ry) rl))
              (def ty (/ rx rl))
              (def tangential (+ (* dx tx) (* dy ty)))
              (set dx (* tangential tx))
              (set dy (* tangential ty)))
            (def dl (math/hypot dx dy))
            (when (> dl 1e-9)
              (def limited (min max-step dl))
              (var nx (+ (pu 0) (* (/ dx dl) limited)))
              (var ny (+ (pu 1) (* (/ dy dl) limited)))
              (when strict
                (def nrx (- nx cx))
                (def nry (- ny cy))
                (def nrl (math/hypot nrx nry))
                (when (> nrl 1e-9)
                  (set nx (+ cx (* (/ nrx nrl) (radii u))))
                  (set ny (+ cy (* (/ nry nrl) (radii u))))))
              (put pos u [nx ny])
              (+= total limited)
              (++ moved))))
        (when (or (zero? moved) (< (/ total moved) (* k 0.002)))
          (break))))
    pos))


# ==============================================================================
#  Radial Layout (ref. Tamassia)
# ==============================================================================

(define layout-radial
  ```Deterministic radial layout, subtree sectors placed in concentric circles.

 Inspired by the radial layouts described by Tamassia (Handbook of Graph Drawing
 and Visualization). A root is placed at the centre and each BFS layer forms a
 concentric ring. Children are allocated angular sectors proportional to subtree
 leaf counts, so each subtree is drawn inside its parent's wedge and edges don't
 cross the centre.
   Good for trees, phylogenetic diagrams, and hub-and-spoke networks.

   &keys
     :root           — center node (default: heuristic)
     :width          — canvas width  (default 10.0)
     :height         — canvas height (default 10.0)
     :spacing        — radial distance between layers (default 2.0)
     :arc            — minimum arc length per node (default 1.2)
     :radius-power   — exponent applied to ring radii (default 1.0).
                       r < 1 compresses outer rings, r > 1 spreads them out.
     :strict-radial   — keep overlapped nodes on their ring (default true).
     :prevent-overlap — push same-ring nodes apart (default false)
     :node-size       — node diameter for overlap tests (default 1.0)
     :node-spacing    — extra clearance between node edges (default 0.0)


     :max-prevent-overlap-iterations — cap on the overlap pass (default 200)

   Returns {:pos {node [x y]} :eligible true :root node}```
  [g :weighted & keys] :table
  (let [keys (table ;keys)
        nodes (canonical-nodes (r-nodes g))
        n (length nodes)
        width (get keys :width 10.0)
        height (get keys :height 10.0)
        spacing (get keys :spacing 2.0)
        arc (get keys :arc 1.2)
        radius-power (get keys :radius-power 1.0)
        directed (structurally-directed? g)]
    (cond
      (<= n 0) @{:pos @{} :eligible true}
      (= n 1) @{:pos @{(nodes 0) [(/ width 2) (/ height 2)]}
                :eligible true :root (nodes 0)}
      (let [root (get keys :root (_tree-roots g))
            layers (_bfs-layers g root)
            n-layers (length layers)
            depth @{}
            min-radius @{}
            order @[root]
            parent @{root nil}
            children @{}
            seen @{root true}
            weights @{}
            cx (/ width 2)
            cy (/ height 2)
            pos @{}
            span @{root [0 (* 2 _pi)]}
            unplaced @[]]
        # BFS depth of every node
        (loop [li :range [0 n-layers]]
          (each name (layers li) (put depth name li)))
        # minimum ring radius per layer. nodes keep :arc angular spacing
        (loop [li :range [0 n-layers]]
          (put min-radius li
               (max (* spacing li) (/ (* (length (layers li)) arc) (* 2 _pi)))))
        (loop [li :range [1 n-layers]]
          (put min-radius li
               (max (get min-radius li)
                    (+ (get min-radius (- li 1)) spacing))))
        # Optional radial remap.
        (when (and (not= radius-power 1.0) (> spacing 0))
          (loop [li :range [1 n-layers]]
            (put min-radius li
                 (* spacing
                    (math/pow (/ (get min-radius li) spacing)
                              radius-power)))))
        # BFS spanning tree rooted at root: traversal order, parents, children
        (var qi 0)
        (while (< qi (length order))
          (def u (order qi))
          (def ch @[])
          (loop [[v _] :pairs (or (get (r-adjacency g) u) @{})]
            (when (and (not (get seen v))
                       (or (not directed) (get-in (r-adjacency g) [u v])))
              (put seen v true)
              (put parent v u)
              (array/push ch v)))
          (put children u ch)
          (each v ch (array/push order v))
          (++ qi))
        # subtree leaf counts (post-order over BFS tree)
        (loop [i :down [(- (length order) 1) 0]]
          (def u (order i))
          (def ch (get children u))
          (if (zero? (length ch))
            (put weights u 1)
            (put weights u
                 (reduce (fn [acc c] (+ acc (get weights c))) 0 ch))))
        # place the root at the centre, then each node at centre of its wedge
        (put pos root [cx cy])
        (each u order
          (def [a0 a1] (get span u))
          (unless (= u root)
            (def r (get min-radius (get depth u)))
            (def mid (/ (+ a0 a1) 2))
            (put pos u [(+ cx (* r (math/cos mid)))
                        (+ cy (* r (math/sin mid)))]))
          (def ch (get children u))
          (when (> (length ch) 0)
            (def total-w (reduce (fn [acc c] (+ acc (get weights c))) 0 ch))
            (var acc a0)
            (each ci ch
              (def slice (/ (* (- a1 a0) (get weights ci)) total-w))
              (put span ci [acc (+ acc slice)])
              (set acc (+ acc slice)))))
        # disconnected nodes: evenly spaced on a ring past the last layer
        (each u nodes (unless (get seen u) (array/push unplaced u)))
        (when (> (length unplaced) 0)
          (def nn (length unplaced))
          (def r-rem (max (* spacing n-layers) (/ (* nn arc) (* 2 _pi))))
          (loop [i :range [0 nn]]
            (def a (* (/ (* 2 _pi) nn) i))
            (put pos (unplaced i) [(+ cx (* r-rem (math/cos a)))
                                   (+ cy (* r-rem (math/sin a)))])))
        (when (get keys :prevent-overlap false)
          (_prevent-ring-overlap pos root keys))
        @{:pos pos :eligible true :root root}))))
