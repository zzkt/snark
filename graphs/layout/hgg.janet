# -*- mode: janet; -*-
# graphs/layout/hgg: hyperbolic geometric graph (HGG) placement

#  The layout places nodes in a hyperbolic disk, radius R and curvature -zeta^2
#  Angles are uniform on [0, 2pi) with radii;
#
#   rho(r) = alpha * sinh(alpha r) / (cosh(alpha R) - 1)
#
#  the radial density is applied to an existing graph; high-degree nodes take
#  the inner quantiles, low-degree nodes move toward the boundary, and the
#  hyperbolic polar coordinates are mapped to the Poincare disk for display.
#
#  References
#   - Krioukov et al., Hyperbolic geometry of complex networks"

(import deft :prefix "")
(import ../types :prefix "")
(import ../util :prefix "")
(import ./common :prefix "")
(import ../record :prefix "r-")

(defn- _degrees
  "Undirected degree for every node, self-loops ignored."
  [g nodes]
  (def deg @{})
  (each u nodes (put deg u 0))
  (eachp [u tbl] (r-adjacency g)
    (eachp [v _] tbl
      (when (and (not= u v) (get deg v))
        (put deg u (+ (get deg u 0) 1))
        (put deg v (+ (get deg v 0) 1)))))
  deg)

(defn- _by-degree
  "Degree-descending order, ties broken by node name."
  [deg]
  (fn [a b]
    (def da (get deg a 0))
    (def db (get deg b 0))
    (cond
      (> da db) -1
      (< da db) 1
      (node-cmp a b))))

(defn- _shuffle!
  "In-place Fisher-Yates shuffle using the current PRNG."
  [arr]
  (loop [i :down [(dec (length arr)) 0]]
    (def j (math/floor (* (+ i 1) (math/random))))
    (def tmp (arr i))
    (put arr i (arr j))
    (put arr j tmp))
  arr)

(defn- _radius-at
  ```Inverse CDF of the HGG radial density at quantile u in [0, 1]:
  r = acosh(1 + u*(cosh(alpha R) - 1)) / alpha.```
  [u alpha R]
  (if (or (<= alpha 1e-12) (<= R 1e-12))
    (* u R)
    (let [span (- (math/cosh (* alpha R)) 1.0)]
      (if (< span 1e-12)
        (* u R)
        (/ (math/acosh (+ 1.0 (* u span))) alpha)))))

(define layout-hgg
  ```Hyperbolic geometric graph placement.

  Places nodes in the Poincare disk using the HGG radial density. Nodes are
  ordered by degree (default) or randomly, and stratified into `ceil(log2 n)`
  equal-count radial bands. Each node gets a random radius inside its band and
  an independent angular slot. Hubs should sit near the centre and low-degree
  nodes near the boundary.

  &keys
    :width         — canvas width  (default 10.0)
    :height        — canvas height (default 10.0)
    :alpha         — HGG growth parameter (default 1.0)
                     when alpha = curvature, the density is uniform, smaller
                     values pull more nodes toward the centre.
    :radius        — hyperbolic disk radius R (default max(1, log(n+1)))
    :curvature     — zeta, curvature -zeta^2 (default 1.0)
    :projection    — :native maps r/R linearly to the disk (default)
                     :poincare applies a hyperbolic tanh mapping
    :order         — :degree (default), :canonical, or :random (seeded)
    :start-angle   — angle of the first node in radians (default 0.0)
    :jitter        — angular jitter as a fraction of one slot (default 0.0)
    :seed          — seed for :order :random and jitter (default 0)

  Returns {:pos {node [x y]} :eligible true :hyperbolic {node [r theta]}
           :radius R :alpha alpha :curvature zeta :root node}
```
  [g :weighted & keys] :table
  (let [opts (table ;keys)
        nodes (canonical-nodes (r-nodes g))
        n (length nodes)
        width (get opts :width 10.0)
        height (get opts :height 10.0)
        alpha (get opts :alpha 1.0)
        disk-radius (get opts :radius (max 1.0 (math/log (+ n 1))))
        zeta (get opts :curvature 1.0)
        projection (get opts :projection :native)
        order (get opts :order :degree)
        start (get opts :start-angle 0.0)
        jitter (get opts :jitter 0.0)
        seed (get opts :seed 0)]
    (cond
      (<= n 0) @{:pos @{} :eligible true :hyperbolic @{}
                 :radius disk-radius :alpha alpha :curvature zeta
                 :projection projection}
      (= n 1) (let [v (nodes 0)]
                @{:pos @{v [(/ width 2) (/ height 2)]}
                  :eligible true :hyperbolic @{v @[0.0 0.0]}
                  :radius disk-radius :alpha alpha :curvature zeta
                  :projection projection :root v})
      (let [deg (_degrees g nodes)
            _ (math/seedrandom seed)
            ordered (case order
                      :canonical nodes
                      :random (_shuffle! (array/slice nodes))
                      (sort-with (array/slice nodes) (_by-degree deg)))
            k (max 1 (math/ceil (/ (math/log n) (math/log 2))))
            geom-radius (* 0.45 (min width height))
            cx (/ width 2)
            cy (/ height 2)
            denom (math/tanh (* zeta disk-radius 0.5))
            step (/ (* 2 math/pi) (max 1 n))
            angle-slots @[]
            pos @{}
            hyp @{}]
        (loop [i :range [0 n]]
          (array/push angle-slots (+ start (* step i))))
        (_shuffle! angle-slots)
        (loop [i :range [0 n]]
          (def v (ordered i))
          (def band (min (dec k) (math/floor (/ (* i k) n))))
          (def u (/ (+ band (math/random)) k))
          (def r (_radius-at u alpha disk-radius))
          (def theta (mod (+ (angle-slots i)
                             (if (> jitter 0)
                               (* jitter step (- (math/random) 0.5))
                               0.0))
                          (* 2 math/pi)))
          (def rho
            (case projection
              :native (if (> disk-radius 1e-12) (/ r disk-radius) 0.0)
              :poincare (if (> denom 1e-12)
                          (/ (math/tanh (* zeta r 0.5)) denom)
                          (if (> disk-radius 1e-12) (/ r disk-radius) 0.0))
              (error (string "layout-hgg: unknown :projection " projection))))
          (put hyp v @[r theta])
          (put pos v [(+ cx (* geom-radius rho (math/cos theta)))
                      (+ cy (* geom-radius rho (math/sin theta)))]))
        @{:pos pos :eligible true :hyperbolic hyp
          :radius disk-radius :alpha alpha :curvature zeta
          :projection projection
          :root (ordered 0)}))))
