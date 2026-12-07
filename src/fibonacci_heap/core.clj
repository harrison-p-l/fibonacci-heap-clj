(ns fibonacci-heap.core
  "A persistent Fibonacci heap that behaves like a priority map: keys are
  items, values are their priorities, and `peek`/`pop` give the entry with
  the lowest priority according to the heap's comparator."
  (:import (clojure.lang APersistentMap
                         IHashEq
                         ILookup
                         IPersistentMap
                         IPersistentStack
                         IReduce
                         MapEntry
                         MapEquivalence)
           (java.util Map)))

(defrecord Node [priority parent children mark])

(defn make-node
  [priority]
  (map->Node {:priority priority
              :mark     false
              :children #{}}))

(defn node-get [k m prop] (get-in m [k prop]))


(def ^:dynamic debug false)

;; For debugging purposes.
(defn check-node
  [nodes k]
  (assert (not (contains? nodes nil)) nodes)
  (let [parent          (node-get k nodes :parent)
        parent-children (-> k
                            (node-get nodes :parent)
                            (node-get nodes :children))
        children        (node-get k nodes :children)]
    (when parent
      (assert (parent-children k)
              {:k     k
               :p     parent
               :pc    parent-children
               :nodes nodes}))
    (doseq [child children]
      (let [cp (node-get child nodes :parent)]
        (assert (= cp k)
                {:k     k
                 :cs    children
                 :c     child
                 :cp    cp
                 :nodes nodes})))))

(defprotocol Checked
  (check-nodes [this]))

(defprotocol Heap
  (p< [h k1 k2])
  (link [h k parent])
  (cut [h k parent])
  (cascading-cut [h parent])
  (insert [h k priority])
  (remove-min [h])
  (consolidate [h])
  (decrease-priority [h k priority]
                     [h k priority delete?]))

(extend-protocol Checked
 APersistentMap
   (check-nodes [nodes]
     (when debug
       (doseq [[k _] nodes]
         (check-node nodes k)))
     nodes))

;; The heap's algorithm runs on HeapCore, a type that implements only the
;; two internal protocols. FibonacciHeap, the public type, implements many
;; interfaces (IPersistentMap, java.util.Map, IHashEq, ...), and on JDKs before
;; 23 every protocol call or instance check against a type with many
;; interfaces pays for a longer secondary-supers scan (JDK-8180450). Keeping
;; the hot loop on the narrow type keeps that cost to one conversion per
;; public operation.
(deftype HeapCore [min-k cmp roots nodes]
  Checked
    (check-nodes [this]
      (when debug
        (assert (or (and (nil? min-k) (empty? nodes)) (contains? nodes min-k))
                {:min   min-k
                 :nodes (into {} nodes)})
        (doseq [[k _] nodes]
          (check-node nodes k)))
      this)
  Heap
    (p< [_ k1 k2]
      (let [p1 (node-get k1 nodes :priority)
            p2 (node-get k2 nodes :priority)]
        (if (some nil? [p1 p2])
          (throw (ex-info ""
                          {:n1    k1
                           :n2    k2
                           :nodes nodes}))
          (cmp p1 p2))))
    (cascading-cut [this k]
      (let [parent (node-get k nodes :parent)]
        (if (nil? parent)
          this
          (if (node-get k nodes :mark)
            (-> this
                (cut parent k)
                (cascading-cut parent))
            (HeapCore. min-k cmp roots (assoc-in nodes [k :mark] true))))))
    (cut [_ parent k]
      (let [nodes (-> nodes
                      (check-nodes)
                      (update-in [parent :children] disj k)
                      (assoc-in [k :parent] nil)
                      (assoc-in [k :mark] false))
            roots (conj roots k)]
        (HeapCore. min-k cmp roots nodes)))
    (insert [_ k priority]
      (let [nodes         (->> priority
                               make-node
                               (assoc nodes k))
            roots         (conj (or roots #{}) k)
            [min-k nodes] (if min-k
                            (let [min-k (if (p< (HeapCore. min-k
                                                                cmp
                                                                roots
                                                                nodes)
                                                k
                                                min-k)
                                          k
                                          min-k)]
                              [min-k nodes])
                            [k nodes])]
        (-> min-k
            (HeapCore. cmp roots nodes)
            (check-nodes))))
    (link [_ parent k]
      (let [curr-parent (node-get k nodes :parent)
            nodes       (-> nodes
                            (cond-> curr-parent (update-in [curr-parent
                                                            :children]
                                                           disj
                                                           k))
                            (assoc-in [k :parent] parent)
                            (update-in [parent :children] (fnil conj #{}) k)
                            (assoc-in [k :mark] false))
            roots       (disj roots k)]
        (HeapCore. min-k cmp roots nodes)))
    (consolidate [_]
      (let [[roots nodes A]
            (loop [roots roots
                   nodes nodes
                   A     {}
                   ws    roots]
              (let [w (first ws)
                    ws (disj ws w)
                    [roots nodes A x ws d]
                    (loop [roots  roots
                           nodes  nodes
                           A      A
                           x      w
                           ws     ws
                           next-w w
                           d      (-> x
                                      (node-get nodes :children)
                                      count)]
                      (if-let [y (get A d)]
                        (let [[k parent]  (if
                                            (not (p< (HeapCore. min-k
                                                                     cmp
                                                                     roots
                                                                     nodes)
                                                     x
                                                     y))
                                            [y x]
                                            [x y])
                              [next-w ws] (if (= parent next-w)
                                            [(first ws) (disj ws x)]
                                            [next-w ws])
                              this        (-> min-k
                                              (HeapCore. cmp roots nodes)
                                              (link k parent)
                                              ((fn [this]
                                                 (try
                                                   (check-nodes this)
                                                   (catch AssertionError e
                                                     (throw
                                                      (ex-info
                                                       (ex-message e)
                                                       (assoc (ex-data e)
                                                              :same-degree-roots
                                                              [k parent]))))))))
                              roots       (.roots ^HeapCore this)
                              nodes       (.nodes ^HeapCore this)
                              A           (assoc A d nil)
                              d           (inc d)]
                          (recur roots nodes A k ws next-w d))
                        [roots nodes A x ws d]))
                    A (assoc A d x)]
                (if (empty? ws) [roots nodes A] (recur roots nodes A ws))))
            nodes (check-nodes nodes)
            new-min
            (->> A
                 vals
                 (remove nil?)
                 (reduce
                  (fn [x a]
                    (if (p< (HeapCore. min-k cmp roots nodes) a x) a x))
                  (first roots)))]
        (HeapCore. new-min cmp roots nodes)))
    (remove-min [this]
      (if min-k
        (let [children    (node-get min-k nodes :children)
              roots       (into roots children)
              nodes1      (reduce (fn [nodes child]
                                    (assoc-in nodes [child :parent] nil))
                                  nodes
                                  children)
              roots       (disj roots min-k)
              min-k-right (first roots) ;; TODO naive selection of next min-k
              nodes2      (-> nodes1
                              (dissoc min-k)
                              (check-nodes))]
          (if (empty? roots)
            (HeapCore. nil cmp roots nodes2)
            (-> min-k-right
                (HeapCore. cmp roots nodes2)
                (check-nodes)
                consolidate
                (check-nodes))))
        this))
    (decrease-priority [this k priority]
      (decrease-priority this k priority false))
    (decrease-priority [_ k priority delete?]
      (when (and (not delete?) (cmp (node-get k nodes :priority) priority))
        (throw (ex-info "cannot increase priority value"
                        {:new priority
                         :old (node-get k nodes :priority)
                         :cmp cmp})))
      (let [parent (node-get k nodes :parent)
            this   (-> nodes
                       (assoc-in [k :priority] priority)
                       (->> (HeapCore. min-k cmp roots))
                       (as-> h
                         (if (and parent (or delete? (p< h k parent)))
                           (-> h
                               (cut parent k)
                               (check-nodes)
                               (cascading-cut parent)
                               (check-nodes))
                           h)))
            nodes  (.nodes ^HeapCore this)
            roots  (.roots ^HeapCore this)
            min-k  (.min-k ^HeapCore this)
            min-k  (if (or delete?
                           (p< (HeapCore. min-k cmp roots nodes) k min-k))
                     k
                     min-k)]
        (-> min-k
            (HeapCore. cmp roots nodes)
            (check-nodes)))))

(declare from-core)

(deftype FibonacciHeap [min-k cmp roots nodes]
  Object
    (toString [this] (str (.seq this)))
    (equals [this o] (.equiv this o))
    (hashCode [_]
      (reduce + 0 (map (fn [[k node]] (bit-xor (hash k) (hash (:priority node))))
                       nodes)))
  MapEquivalence
  Map
    (size [_] (count nodes))
    (isEmpty [_] (empty? nodes))
    (containsValue [_ v] (boolean (some #(= v (:priority %)) (vals nodes))))
    (get [_ k] (node-get k nodes :priority))
    (keySet [this] (set (map key (.seq this))))
    (values [this] (map val (.seq this)))
    (entrySet [this] (set (.seq this)))
    (put [_ _ _] (throw (UnsupportedOperationException.)))
    (remove [_ _] (throw (UnsupportedOperationException.)))
    (putAll [_ _] (throw (UnsupportedOperationException.)))
    (clear [_] (throw (UnsupportedOperationException.)))
  IPersistentMap
    (count [_] (count nodes))
    (assoc [this k priority]
      (assert (or (nil? min-k) (contains? nodes min-k))
              {:min   min-k
               :nodes nodes})
      (let [c (HeapCore. min-k cmp roots nodes)]
        (from-core (if (contains? nodes k)
                     (decrease-priority c k priority)
                     (insert c k priority)))))
    (cons [this [k v]] (assoc this k v))
    (empty [_] (FibonacciHeap. nil cmp #{} {}))
    (equiv [this o]
      (and (map? o)
           (= (count nodes) (count o))
           (every? (fn [[k node]]
                     (and (contains? o k) (= (:priority node) (get o k))))
                   nodes)))
    (containsKey [_ k] (contains? nodes k))
    (entryAt [_ k]
      (when (contains? nodes k)
        (MapEntry. k (node-get k nodes :priority))))
    ;; The minimum is known, so the first entry costs nothing; the rest are
    ;; sorted only when walked. This keeps `empty?` and `first` constant time.
    (seq [_]
      (when-not (nil? min-k)
        (cons (MapEntry. min-k (node-get min-k nodes :priority))
              (lazy-seq
               (->> (dissoc nodes min-k)
                    (sort-by (comp :priority val) cmp)
                    (map (fn [[k node]] (MapEntry. k (:priority node)))))))))
    (without [this k]
      (if (contains? nodes k)
        (-> (HeapCore. min-k cmp roots nodes)
            (check-nodes)
            (decrease-priority k nil true)
            (check-nodes)
            remove-min
            (check-nodes)
            from-core)
        this))
  ILookup
    (valAt [_ k] (node-get k nodes :priority))
    (valAt [_ k not-found]
      (if (contains? nodes k) (node-get k nodes :priority) not-found))
  IHashEq
    (hasheq [_]
      (hash-unordered-coll (map (fn [[k node]] (MapEntry. k (:priority node)))
                                nodes)))
  IPersistentStack
    (peek [_]
      (when-not (nil? min-k) (MapEntry. min-k (node-get min-k nodes :priority))))
    (pop [_]
      (-> (HeapCore. min-k cmp roots nodes)
          (check-nodes)
          remove-min
          (check-nodes)
          from-core))
  IReduce
    ;; Reduces over entries in priority order, lowest first.
    (reduce [this f]
      (if (empty? this)
        (f)
        (reduce f (peek this) (pop this))))
    (reduce [this f start]
      (loop [h this ret start]
        (if (empty? h)
          ret
          (let [ret (f ret (peek h))]
            (if (reduced? ret) @ret (recur (pop h) ret)))))))




(defn- from-core
  [^HeapCore c]
  (FibonacciHeap. (.-min-k c) (.-cmp c) (.-roots c) (.-nodes c)))

(defmethod print-method FibonacciHeap [o w] (print-method (seq o) w))

(defn make-heap
  "Returns an empty heap. `cmp` is a less-than predicate on priorities
  (default `<`); the entry whose priority is least under `cmp` is at the top."
  ([cmp] (FibonacciHeap. nil cmp #{} {}))
  ([] (make-heap <)))
