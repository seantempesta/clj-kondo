(ns ^{:no-doc true} clj-kondo.impl.rewrite-clj.node.keyword
  (:require [clj-kondo.impl.rewrite-clj.node.protocols :as node]))

(def ^:dynamic *autoresolve-ns*
  "When bound to a symbol, KeywordNode's `string` method emits bare
  auto-resolved current-ns keywords (`::foo`) as their fully-qualified
  literal form `:<*autoresolve-ns*>/foo`. Used by gen-macros so the
  extracted gen file reads back to the same value regardless of SCI's
  current namespace at hook-load time."
  nil)

(def ^:dynamic *autoresolve-aliases*
  "Source namespace aliases used when materializing `::alias/name` as data."
  {})

;; ## Node

(defrecord KeywordNode [k namespaced?]
  node/Node
  (tag [_] :token)
  (printable-only? [_] false)
  (sexpr [_]
    (cond
      (and namespaced? (not (namespace k)))
      (keyword (name (or *autoresolve-ns* (ns-name *ns*))) (name k))

      (and namespaced? (contains? *autoresolve-aliases*
                                  (symbol (namespace k))))
      (keyword (str (get *autoresolve-aliases* (symbol (namespace k))))
               (name k))

      :else k))
  (length [this]
    (let [c (inc (count (name k)))]
      (if namespaced?
        (inc c)
        (if-let [nspace (namespace k)]
          (+ 1 c (count nspace))
          c))))
  (string [_]
    (if (and namespaced?
             (not (namespace k))
             *autoresolve-ns*)
      (str ":" (name *autoresolve-ns*) "/" (name k))
      (str (when namespaced? ":")
           (pr-str k))))

  Object
  (toString [this]
    (node/string this)))

(node/make-printable! KeywordNode)

;; ## Constructor

(defn keyword-node
  "Create node representing a keyword. If `namespaced?` is given as `true`
   a keyword à la `::x` or `::ns/x` (i.e. namespaced/aliased) is generated."
  [k & [namespaced?]]
  {:pre [(keyword? k)]}
  (->KeywordNode k namespaced?))
