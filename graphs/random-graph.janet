# -*- mode: janet; -*-
# graphs/random-graph: random graph generators

#  The Erdős-Rényi G(n,p) and G(n,m) models and the Barabási-Albert
#  preferential-attachment model.
#
#  References
#   - Diestel 2025, Graph Theory. Ch.11
#   - [Erdős59], [Barabasi99]

(import deft :prefix "")
(import ./simple-graph :prefix "")

# ==============================================================================
#  Helpers
# ==============================================================================

(def π math/pi)

(defn- seed-rng
  "Seed the PRNG when a seed is supplied."
  [&opt seed]
  (when seed (math/seedrandom seed)))

(defn- rand-below
  "Random integer in [0, n)."
  [n] (math/floor (* (math/random) n)))

(defn- rand-float
  "Random float in [0, 1)."
  [] (math/random))

(defn- sample-distinct
  "Sample `m` distinct values from {0 … N-1} uniformly.
 Floyd's subset sampling with one PRNG draw per chosen value."
  [m N]
  (def s @{})
  (for j (- N m) N
    (def t (rand-below (+ j 1)))
    (if (get s t) (put s j true) (put s t true)))
  s)

(defn- ranks->pairs
  ```Map ascending ranks in [0, n(n-1)/2) to unordered pairs {i, j}, i < j.
 Returns an array of [i j] pairs, positionally matching `ranks`.
 ```
  [n ranks]
  (def pairs @[])
  (var i 0)
  (var c 0)
  (var r 0)
  (each k ranks
    (set r (- k c))
    (var per (dec (- n i)))
    (while (>= r per)
      (set c (+ c per))
      (set r (- r per))
      (++ i)
      (set per (dec (- n i))))
    (array/push pairs @[i (+ i 1 r)]))
  pairs)


# ==============================================================================
#  Erdős–Rényi G(n,p)
# ==============================================================================

(define random-graph
  ```Sample an Erdős–Rényi G(n,p) graph.

Sample `n` vertices 0 … n-1, each of the n(n-1)/2 possible edges included
independently with probability `p`. Optional `seed` for reproducibility.

 Returns a graph.
```
  [n :number p :number &opt seed :number] :graph
  (seed-rng seed)
  (def g (make-graph))
  (for i 0 n (graph-add-node g i))
  (for i 0 n
    (for j (+ i 1) n
      (when (< (rand-float) p)
        (graph-add-edge g i j))))
  g)


# ==============================================================================
#  Erdős-Rényi G(n,m)
# ==============================================================================

(define random-graph-edges
  ```Sample an Erdős–Rényi G(n,m) graph.

Sample n vertices 0 … n-1 with exactly m distinct edges chosen uniformly from
the n(n-1)/2 possibilites. Optional `seed` for reproducibility.

 Returns a graph. Raises an error if `m` exceeds the number of possible edges.
```
  [n :number m :number &opt seed :number] :graph
  (seed-rng seed)
  (def g (make-graph))
  (for i 0 n (graph-add-node g i))
  (def total (div (* n (- n 1)) 2))
  (when (> m total)
    (error (string "random-graph-edges: m=" m " exceeds the " total
                   " possible edges of K_" n)))
  # Floyd's subset sampling
  (def ranks (sort (keys (sample-distinct m total))))
  (each pair (ranks->pairs n ranks)
    (graph-add-edge g (pair 0) (pair 1)))
  g)


# ==============================================================================
#  Barabási-Albert preferential attachment
# ==============================================================================

(define barabasi-albert
  ```Barabási–Albert graph on n vertices.

Begin with a clique of `m0` seeds, then add each new vertex connected to `m`
existing vertices are chosen with probability proportional to degree.

 Returns a graph. Raises an error if m0 ≥ n or m > m0.
```
  [n :number m0 :number m :number &opt seed :number] :graph
  (when (or (>= m0 n) (> m m0))
    (error "barabasi-albert: require m ≤ m0 < n"))
  (seed-rng seed)
  (def g (make-graph))
  # seed clique
  (for i 0 m0 (graph-add-node g i))
  (for i 0 m0
    (for j (+ i 1) m0
      (graph-add-edge g i j)))
  # degree-weighted target list
  (def targets @[])
  (each u (keys (g :adj))
    (def d (graph-degree g u))
    (for _ 0 d (array/push targets u)))
  (var v m0)
  (while (< v n)
    (graph-add-node g v)
    (def chosen @{})
    (var cnt 0)
    (while (< cnt m)
      (def t (targets (rand-below (length targets))))
      (when (and (nil? (get chosen t)) (not= t v))
        (put chosen t true)
        (graph-add-edge g v t)
        # each new edge adds one degree to v and t
        (array/push targets v)
        (array/push targets t)
        (++ cnt)))
    (++ v))
  g)


# ==============================================================================
#  Hyperbolic geometric graph (banded generation)
# ==============================================================================

(defn- _hgg-radius
  "Inverse CDF of the HGG radial density at quantile u."
  [u alpha R]
  (if (or (<= alpha 1e-12) (<= R 1e-12))
    (* u R)
    (let [span (- (math/cosh (* alpha R)) 1.0)]
      (if (< span 1e-12)
        (* u R)
        (/ (math/acosh (+ 1.0 (* u span))) alpha)))))

(defn- _hgg-delta-max
  "Largest angular difference that can still be within hyperbolic distance T
   for a point at radius r1 and another at radius r2."
  [r1 r2 T]
  (def denom (* (math/sinh r1) (math/sinh r2)))
  (if (<= denom 1e-12)
    π
    (let [c (/ (- (* (math/cosh r1) (math/cosh r2)) (math/cosh T)) denom)]
      (cond
        (>= c 1.0) π
        (<= c -1.0) 0.0
        (math/acos c)))))

(defn- _hgg-lower-bound
  "First index in sorted `arr[0..n)` whose value is >= x."
  [arr n x]
  (var lo 0)
  (var hi n)
  (while (< lo hi)
    (def mid (div (+ lo hi) 2))
    (if (< (arr mid) x)
      (set lo (+ mid 1))
      (set hi mid)))
  lo)

(defn- _hgg-dist-within?
  "True when the hyperbolic distance between two polar points is at most T."
  [r1 t1 r2 t2 T]
  (var dtheta (math/abs (- t1 t2)))
  (when (> dtheta π) (set dtheta (- (* 2 π) dtheta)))
  (def cosh-d
    (- (* (math/cosh r1) (math/cosh r2))
       (* (math/sinh r1) (math/sinh r2) (math/cos dtheta))))
  (<= cosh-d (math/cosh T)))

(define random-hyperbolic-graph
  ```Generate a random hyperbolic geometric graph.

 Points are stratified into `ceil(log2 n)` radial bands, with each
 containing approximately the same number of points.

 &keys
   :alpha      — HGG growth parameter (default 1.0)
   :radius     — hyperbolic disk radius R (default max(1, log(n+1)))
   :threshold  — edge distance threshold T (default R/2)
   :seed       — random seed for reproducible output

 Returns a :graph with integer nodes 0 … n−1.
```
  [n :number & keys] :graph
   (let [opts (table ;keys)
         alpha (get opts :alpha 1.0)
         R (get opts :radius (max 1.0 (math/log (+ n 1))))
         T (get opts :threshold (max 1.0 (/ R 2)))
         g (make-graph)]
     (seed-rng (get opts :seed))
     (for i 0 n (graph-add-node g i))
     (if (< n 2)
       g
       (let [k (max 1 (math/ceil (/ (math/log n) (math/log 2))))
             bounds (seq [i :range [0 (+ k 1)]]
                         (_hgg-radius (/ i k) alpha R))
             bands (seq [_ :range [0 k]] @[])
             rs (array/new-filled n 0.0)
             ths (array/new-filled n 0.0)]
         (for i 0 n
           (def b (% i k))
           (def u (/ (+ b (rand-float)) k))
           (put rs i (_hgg-radius u alpha R))
           (put ths i (* 2 π (rand-float)))
           (array/push (bands b) @[(ths i) i]))
         (def th2 (seq [_ :range [0 k]] @[]))
         (def id2 (seq [_ :range [0 k]] @[]))
         (for b 0 k
           (def hband (bands b))
           (sort hband (fn [x y] (< (x 0) (y 0))))
           (each p hband
             (array/push (th2 b) (p 0))
             (array/push (id2 b) (p 1)))
           (def m (length hband))
           (for j 0 m
             (array/push (th2 b) (+ (get (th2 b) j) (* 2 π)))
             (array/push (id2 b) (get (id2 b) j))))
         (for v 0 n
           (let [rv (rs v)
                 tv (ths v)]
             (for b 0 k
               (let [lo-r (bounds b)
                     hi-r (bounds (+ b 1))
                     mid-r (/ (+ lo-r hi-r) 2)
                     dmax (max (_hgg-delta-max rv lo-r T)
                               (_hgg-delta-max rv mid-r T)
                               (_hgg-delta-max rv hi-r T))]
                 (when (and (> dmax 0) (<= dmax π))
                   (let [ths-b (th2 b)
                         ids-b (id2 b)
                         m2 (length ths-b)
                         spans @[[(- tv dmax) (+ tv dmax)]
                                 [(+ (- tv dmax) (* 2 π))
                                  (+ (+ tv dmax) (* 2 π))]]]
                     (each [a z] spans
                       (let [lo (_hgg-lower-bound ths-b m2 a)
                             hi (_hgg-lower-bound ths-b m2 z)]
                         (for j lo hi
                           (def w (ids-b j))
                           (when (and (< v w)
                                      (_hgg-dist-within? rv tv (rs w) (ths w) T))
                             (graph-add-edge g v w)))))))))))
         g))))
