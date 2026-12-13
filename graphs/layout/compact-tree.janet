# -*- mode: janet; -*-
# graphs/layout/compact-tree: radial compact tree (non-layered tidy tree)

#  A radial compact box layout. A Reingold-Tilford style non-layered tidy tree
#  is used as a starting point, each subtree is packed sideways as tightly as
#  its sibling contours allow. The cross coordinates are projected onto
#  concentric rings, where every subtree is in its own wedge while letting
#  branches of different depths share a ring.

(import deft :prefix "")
(import ../types :prefix "")
(import ../util :prefix "")
(import ./common :prefix "")
(import ../record :prefix "r-")

# ==============================================================================
#  Non-layered tidy tree (compact-box rectangular frame)
# ==============================================================================

(defn- _bottom [t] (+ (t :y) (t :h)))

(defn- _wt-from-node
  "Wrap the rooted tree in mutable tidy nodes."
  [hier u cross depth-step]
  (def kids @[])
  (each c (get (hier :children) u @[])
    (array/push kids (_wt-from-node hier c cross depth-step)))
  @{:id u
    :w cross
    :h depth-step
    :y (* (get (hier :depth) u) depth-step)
    :c kids
    :cs (length kids)
    :x 0.0 :prelim 0.0 :mod 0.0 :shift 0.0 :change 0.0
    :tl nil :tr nil :el nil :er nil
    :msel 0.0 :mser 0.0})

(defn- _set-extremes [t]
  (if (zero? (t :cs))
    (do (put t :el t) (put t :er t)
        (put t :msel 0.0) (put t :mser 0.0))
    (do
      (put t :el (get ((t :c) 0) :el))
      (put t :msel (get ((t :c) 0) :msel))
      (put t :er (get ((t :c) (- (t :cs) 1)) :er))
      (put t :mser (get ((t :c) (- (t :cs) 1)) :mser)))))

(defn- _next-left-contour [t]
  (if (zero? (t :cs)) (t :tl) ((t :c) 0)))

(defn- _next-right-contour [t]
  (if (zero? (t :cs)) (t :tr) ((t :c) (- (t :cs) 1))))

(defn- _update-iyl [low index ih]
  (var ih ih)
  (while (and ih (>= low (ih :low)))
    (set ih (ih :nxt)))
  @{:low low :index index :nxt ih})

(defn- _distribute-extra [t i si dist]
  (unless (= si (- i 1))
    (def nr (- i si))
    (def next ((t :c) (+ si 1)))
    (def cur ((t :c) i))
    (put next :shift (+ (next :shift) (/ dist nr)))
    (put cur :shift (- (cur :shift) (/ dist nr)))
    (put cur :change (- (cur :change) (- dist (/ dist nr))))))

(defn- _move-subtree [t i si dist]
  (def ci ((t :c) i))
  (put ci :mod (+ (ci :mod) dist))
  (put ci :msel (+ (ci :msel) dist))
  (put ci :mser (+ (ci :mser) dist))
  (_distribute-extra t i si dist))

(defn- _set-left-thread [t i cl modsumcl]
  (def first ((t :c) 0))
  (def li (first :el))
  (put li :tl cl)
  (def diff (- (- modsumcl (cl :mod)) (first :msel)))
  (put li :mod (+ (li :mod) diff))
  (put li :prelim (- (li :prelim) diff))
  (put first :el (get ((t :c) i) :el))
  (put first :msel (get ((t :c) i) :msel)))

(defn- _set-right-thread [t i sr modsumsr]
  (def cur ((t :c) i))
  (def ri (cur :er))
  (put ri :tr sr)
  (def diff (- (- modsumsr (sr :mod)) (cur :mser)))
  (put ri :mod (+ (ri :mod) diff))
  (put ri :prelim (- (ri :prelim) diff))
  (put cur :er (get ((t :c) (- i 1)) :er))
  (put cur :mser (get ((t :c) (- i 1)) :mser)))

(defn- _separate [t i ih]
  (var ih ih)
  (var sr ((t :c) (- i 1)))
  (var mssr (sr :mod))
  (var cl ((t :c) i))
  (var mscl (cl :mod))
  (while (and sr cl)
    (when (and ih (> (_bottom sr) (ih :low)))
      (set ih (ih :nxt)))
    (def dist (- (+ mssr (sr :prelim) (sr :w))
                 (+ mscl (cl :prelim))))
    (when (> dist 0)
      (set mscl (+ mscl dist))
      (when ih (_move-subtree t i (ih :index) dist)))
    (def sy (_bottom sr))
    (def cy (_bottom cl))
    (when (<= sy cy)
      (set sr (_next-right-contour sr))
      (when sr (set mssr (+ mssr (sr :mod)))))
    (when (>= sy cy)
      (set cl (_next-left-contour cl))
      (when cl (set mscl (+ mscl (cl :mod))))))
  (cond
    (and (nil? sr) cl) (_set-left-thread t i cl mscl)
    (and sr (nil? cl)) (_set-right-thread t i sr mssr)))

(defn- _position-root [t]
  (let [c (t :c)
        cs (t :cs)
        first (c 0)
        last (c (- cs 1))]
    (put t :prelim
       (- (/ (+ (first :prelim) (first :mod)
                (last :mod) (last :prelim) (last :w))
             2)
          (/ (t :w) 2)))))

(defn- _add-child-spacing [t]
  (var d 0.0)
  (var modsumdelta 0.0)
  (each c (t :c)
    (+= d (c :shift))
    (+= modsumdelta (+ d (c :change)))
    (put c :mod (+ (c :mod) modsumdelta))))

(defn- _second-walk [t modsum]
  (def m (+ modsum (t :mod)))
  (put t :x (+ (t :prelim) m))
  (_add-child-spacing t)
  (each c (t :c) (_second-walk c m)))

(defn- _first-walk [t]
  (if (zero? (t :cs))
    (_set-extremes t)
    (let [first ((t :c) 0)]
      (_first-walk first)
      (var ih (_update-iyl (_bottom (first :el)) 0 nil))
      (loop [i :range [1 (t :cs)]]
        (def ci ((t :c) i))
        (_first-walk ci)
        (def min-y (_bottom (ci :er)))
        (_separate t i ih)
        (set ih (_update-iyl min-y i ih)))
      (_position-root t)
      (_set-extremes t))))

(defn- _assign-cross [t y]
  (put y (t :id) (t :x))
  (each c (t :c) (_assign-cross c y)))

(defn- _compact-tree-coords
  "Rectilinear compact-box frame: :x depth, :y cross position."
  [hier opts]
  (let [root (hier :root)
        node-w (get opts :node-width 1.0)
        node-h (get opts :node-height 1.0)
        hgap (get opts :hgap 1.0)
        vgap (get opts :vgap 0.5)
        depth-step (+ node-w (* 2 hgap))
        cross (+ node-h (* 2 vgap))
        wt (_wt-from-node hier root cross depth-step)
        y @{}]
    (_first-walk wt)
    (_second-walk wt 0)
    (_assign-cross wt y)
    # normalise the cross axis to start at zero
    (def mn (reduce (fn [m v] (min m v)) math/inf (values y)))
    (eachp [k v] y (put y k (- v mn)))
    (def x @{})
    (eachp [u _] y (put x u (* (get (hier :depth) u) depth-step)))
    @{:x x :y y}))

(define layout-radial-compact-tree
  ```Radial compact tree: tidy tree packed sideways, wrapped onto rings.

 Builds a BFS spanning tree from :root (or a degree heuristic), runs the
 non-layered tidy (Reingold-Tilford) algorithm and projects the resulting
 depth/cross coordinates onto concentric rings. Unlike the radial dendrogram,
 leaves of different subtrees may sit at different depths; the tidy pass keeps
 sibling subtrees from colliding.

  Good for shallow, wide hierarchies and taxonomies.

  &keys
    :root         — centre node (default: degree heuristic)
    :width        — canvas width  (default 10.0)
    :height       — canvas height (default 10.0)
    :radius       — outermost ring radius (default 0.45 * min(width, height))
    :rank-sep     — radial distance per depth rank. Overrides :radius scale
    :leaf-gap     — minimum chord distance between adjacent leaves
    :start-angle  — angle of the first leaf in radians (default 0.0)
    :node-width   — node width in layout units (default 1.0)
    :node-height  — node height in layout units (default 1.0)
    :hgap         — depth gap between adjacent ranks (default 1.0)
    :vgap         — cross gap between siblings (default 0.5)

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
            coords (_compact-tree-coords hier opts)
            leaf-count (length (_dfs-leaves (hier :children) root))
            pos (_radial-project
                  (coords :x) (coords :y) root
                  (merge opts @{:unplaced (hier :unplaced)
                                :leaf-count leaf-count}))]
        @{:pos pos :eligible true :root root :radial true}))))
