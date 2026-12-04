# -*- mode: janet; -*-
# graphs/layout/force-large: Barnes-Hut Fruchterman-Reingold for large graphs

#  The exhaustive pair repulsion used in FR is O(n^2) per iteration, which
#  is fine for hundreds of nodes, but slow for larger graphs. This layout
#  keeps the same deterministic FR model but groups distant nodes in a quadtree
#  and applies their combined mass once, using Barnes-Hut approximation,
#  which is closer to O(n log n) per iteration.

(import deft :prefix "")
(import ../types :prefix "")
(import ../util :prefix "")
(import ./common :prefix "_cm_")
(import ../record :prefix "r-")

(def _pi math/pi)

(defn- _norm [dx dy] (math/sqrt (+ (* dx dx) (* dy dy))))

(defn- _bbox
  "Padded bounds [x0 y0 x1 y1] of the current positions."
  [xs ys]
  (var mnx math/inf) (var mny math/inf)
  (var mxx (* -1 math/inf)) (var mxy (* -1 math/inf))
  (loop [i :range [0 (length xs)]]
    (def x (xs i))
    (def y (ys i))
    (set mnx (min mnx x)) (set mny (min mny y))
    (set mxx (max mxx x)) (set mxy (max mxy y)))
  (def pad (max 1.0 (* 0.01 (max (- mxx mnx) (- mxy mny)))))
  @[(- mnx pad) (- mny pad) (+ mxx pad) (+ mxy pad)])

# ==============================================================================
#  Quadtree
# ==============================================================================

(defn- _quad-build
  ```Build a quadtree cell over `idxs` for the positions in `xs`/`ys`.```
  [xs ys idxs x0 y0 x1 y1 depth]
  (def n (length idxs))
  (var sx 0.0)
  (var sy 0.0)
  (each i idxs
    (+= sx (xs i))
    (+= sy (ys i)))
  (def cell @{:x0 x0 :y0 y0 :x1 x1 :y1 y1
              :mass (+ 0.0 n)
              :cx (/ sx n) :cy (/ sy n)
              :leaf nil :children nil})
  (if (or (<= n 4) (>= depth 24))
    (put cell :leaf idxs)
    (let [mx (/ (+ x0 x1) 2)
          my (/ (+ y0 y1) 2)
          qs @[@[] @[] @[] @[]]]
      (each i idxs
        (def qx (if (< (xs i) mx) 0 1))
        (def qy (if (< (ys i) my) 0 1))
        (array/push (qs (+ (* qy 2) qx)) i))
      (def kids @[])
      (loop [k :range [0 4]]
        (def q (qs k))
        (when (pos? (length q))
          (def right? (or (= k 1) (= k 3)))
          (def bottom? (or (= k 2) (= k 3)))
          (array/push kids
            (_quad-build xs ys q
                         (if right? mx x0) (if bottom? my y0)
                         (if right? x1 mx) (if bottom? y1 my)
                         (+ depth 1)))))
      (put cell :children kids)))
  cell)

(defn- _quad-accumulate
  "Add the repulsion on node `i` from `cell` into fx/fy."
  [cell i xs ys k theta fx fy]
  (when cell
    (def leaf (cell :leaf))
    (if leaf
      (each j leaf
        (unless (= i j)
          (def dx (- (xs i) (xs j)))
          (def dy (- (ys i) (ys j)))
          (var dist (max 0.01 (_norm dx dy)))
          (def f (/ (* k k) dist))
          (+= (fx i) (* f (/ dx dist)))
          (+= (fy i) (* f (/ dy dist)))))
      (let [dx (- (xs i) (cell :cx))
            dy (- (ys i) (cell :cy))
            dist (max 0.01 (_norm dx dy))
            size (max (- (cell :x1) (cell :x0))
                      (- (cell :y1) (cell :y0)))
            # never approximate a cell that contains the node itself
            contains? (and (>= (xs i) (cell :x0)) (<= (xs i) (cell :x1))
                           (>= (ys i) (cell :y0)) (<= (ys i) (cell :y1)))]
        (if (and (not contains?) (< (/ size dist) theta))
          (let [f (/ (* k k (cell :mass)) dist)]
            (+= (fx i) (* f (/ dx dist)))
            (+= (fy i) (* f (/ dy dist))))
          (each child (cell :children)
            (_quad-accumulate child i xs ys k theta fx fy)))))))

(defn- _fit-to-canvas
  "Scale and centre the drawing to fit inside the canvas with a margin."
  [xs ys width height margin]
  (var mnx math/inf) (var mny math/inf)
  (var mxx -1e18) (var mxy -1e18)
  (loop [i :range [0 (length xs)]]
    (def x (xs i))
    (def y (ys i))
    (set mnx (min mnx x)) (set mxx (max mxx x))
    (set mny (min mny y)) (set mxy (max mxy y)))
  (def sx (- mxx mnx))
  (def sy (- mxy mny))
  (def avail-w (max 1e-9 (- width (* 2 margin))))
  (def avail-h (max 1e-9 (- height (* 2 margin))))
  (def scale (min (if (> sx 1e-12) (/ avail-w sx) math/inf)
                  (if (> sy 1e-12) (/ avail-h sy) math/inf)))
  (def scale (if (or (not (number? scale)) (<= scale 0.0) (= scale math/inf)
                      (= scale (* -1 math/inf)))
                1.0 scale))
  (def ox (+ margin (- (/ width 2) (* scale (/ (+ mnx mxx) 2)))))
  (def oy (+ margin (- (/ height 2) (* scale (/ (+ mny mxy) 2)))))
  (loop [i :range [0 (length xs)]]
    (put xs i (+ (* scale (xs i)) ox))
    (put ys i (+ (* scale (ys i)) oy))))

# ==============================================================================
#  Layout
# ==============================================================================

(define layout-force-large
  ```Force-directed layout using Barnes-Hut repulsion.

  Deterministic Fruchterman-Reingold like layout-force, where distant nodes are
  grouped in a quadtree and repel as a single mass. Each iteration should be
  O(n log n) rather than of O(n^2). The drawing is approximate.

  &keys
    :width       — canvas width  (default 10.0)
    :height      — canvas height (default 10.0)
    :iterations  — cooling iterations (default 100)
    :gravity     — pull toward centre strength (default 0.05)
    :edge-weight — weight for attractive forces (default 1.0)
    :theta       — Barnes-Hut opening angle. Smaller is more exact but slower
                   (default 0.9)
    :cooling     — "linear" or "exponential" (default "exponential")
    :seed        — random seed for deterministic initial jitter (default 0)

 Returns {:pos {node [x y]} :eligible true :iterations n :k float  :theta float}
```
  [g :weighted & keys] :table
  (let [opts (table ;keys)
        nodes (canonical-nodes (r-nodes g))
        n (length nodes)
        width (get opts :width 10.0)
        height (get opts :height 10.0)
        iterations (get opts :iterations 100)
        gravity (get opts :gravity 0.05)
        edge-weight (get opts :edge-weight 1.0)
        theta (get opts :theta 0.9)
        cooling (get opts :cooling "exponential")
        seed (get opts :seed 0)]
    (cond
      (<= n 0) @{:pos @{} :eligible true :iterations 0 :k 0.0 :theta theta}
      (= n 1) @{:pos @{(nodes 0) [(/ width 2) (/ height 2)]}
                :eligible true :iterations 0 :k 0.0 :theta theta}
      (let [step (/ (* 2 _pi) n)
            area (* width height)
            k (math/sqrt (/ area n))
            cx (/ width 2)
            cy (/ height 2)
            radius (* (min width height) 0.4)
            t0 (/ width 10)
            xs @[]
            ys @[]
            fx (array/new-filled n 0.0)
            fy (array/new-filled n 0.0)
            index @{}
            pos @{}
            edges (_cm__unique-edges g)]
        (math/seedrandom seed)
        (loop [i :range [0 n]]
          (def angle (* step i))
          (def jitter (* 0.05 (math/random)))
          (array/push xs (+ cx (* radius (math/cos (+ angle jitter)))))
          (array/push ys (+ cy (* radius (math/sin (+ angle jitter)))))
          (put index (nodes i) i))
        (var temp t0)
        (loop [iter :range [0 iterations]]
          (loop [i :range [0 n]]
            (put fx i 0.0)
            (put fy i 0.0))
          (def [x0 y0 x1 y1] (_bbox xs ys))
          (def tree (_quad-build xs ys (range 0 n) x0 y0 x1 y1 0))
          (loop [i :range [0 n]]
            (_quad-accumulate tree i xs ys k theta fx fy))
          (each edge edges
            (def u (get index (edge 0)))
            (def v (get index (edge 1)))
            (when (and u v (not= u v))
              (def dx (- (xs u) (xs v)))
              (def dy (- (ys u) (ys v)))
              (var dist (max 0.01 (_norm dx dy)))
              (def f (/ (* dist dist edge-weight) k))
              (def ax (* f (/ dx dist)))
              (def ay (* f (/ dy dist)))
              (-= (fx u) ax) (-= (fy u) ay)
              (+= (fx v) ax) (+= (fy v) ay)))
          (when (> gravity 0)
            (loop [i :range [0 n]]
              (+= (fx i) (* gravity (- (xs i) cx)))
              (+= (fy i) (* gravity (- (ys i) cy)))))
          (loop [i :range [0 n]]
            (def dx (fx i))
            (def dy (fy i))
            (def dist (_norm dx dy))
            (when (> dist 0.01)
              (def scale (min 1 (/ temp dist)))
              (put xs i (+ (xs i) (* dx scale)))
              (put ys i (+ (ys i) (* dy scale)))))
          (if (= cooling "exponential")
            (set temp (* t0 (math/exp (- (* 3 (/ (+ iter 1) iterations))))))
            (set temp (* t0 (- 1 (/ (+ iter 1) iterations))))))
        (_fit-to-canvas xs ys width height 0.5)
        (loop [i :range [0 n]]
          (put pos (nodes i) [(xs i) (ys i)]))
        @{:pos pos :eligible true :iterations iterations
          :k k :theta theta}))))
