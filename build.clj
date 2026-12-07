(ns build
  "Build and release tasks.

  clojure -T:build test                      ; run the tests
  clojure -T:build jar    :version '\"1.0.0\"' ; write target/*.jar and its pom
  clojure -T:build install :version '\"1.0.0\"' ; install the jar into ~/.m2
  clojure -T:build deploy :version '\"1.0.0\"' ; push the jar to Clojars

  The version can also come from the VERSION environment variable. deploy reads
  CLOJARS_USERNAME and CLOJARS_PASSWORD (a Clojars deploy token)."
  (:refer-clojure :exclude [test])
  (:require [clojure.tools.build.api :as b]))

(def lib 'io.github.harrison-p-l/fibonacci-heap-clj)
(def repo-url "https://github.com/harrison-p-l/fibonacci-heap-clj")
(def class-dir "target/classes")

(defn- version [opts]
  (or (:version opts)
      (System/getenv "VERSION")
      (throw (ex-info "Pass :version or set VERSION" {}))))

(defn- jar-opts [opts]
  (let [v (version opts)]
    (assoc opts
           :lib       lib
           :version   v
           :jar-file  (format "target/%s-%s.jar" (name lib) v)
           :basis     (b/create-basis {})
           :class-dir class-dir
           :target    "target"
           :src-dirs  ["src"]
           :scm       {:url                 repo-url
                       :connection          "scm:git:https://github.com/harrison-p-l/fibonacci-heap-clj.git"
                       :developerConnection "scm:git:ssh://git@github.com/harrison-p-l/fibonacci-heap-clj.git"
                       :tag                 (str "v" v)}
           :pom-data  [[:description "A persistent, pure Clojure Fibonacci heap that works like a priority map."]
                       [:url repo-url]
                       ;; Keep in step with LICENSE.
                       [:licenses
                        [:license
                         [:name "Eclipse Public License 1.0"]
                         [:url "https://www.eclipse.org/legal/epl-v10.html"]]]])))

(defn test "Run the tests." [opts]
  (let [basis (b/create-basis {:aliases [:test]})
        cmds  (b/java-command {:basis     basis
                               :main      'clojure.main
                               :main-args ["-m" "cognitect.test-runner"]})
        {:keys [exit]} (b/process cmds)]
    (when-not (zero? exit) (throw (ex-info "Tests failed" {:exit exit}))))
  opts)

(defn clean [opts] (b/delete {:path "target"}) opts)

(defn jar "Write the jar and its pom to target/." [opts]
  (clean opts)
  (let [opts (jar-opts opts)]
    (println "Writing" (:jar-file opts))
    (b/write-pom opts)
    (b/copy-dir {:src-dirs ["src"] :target-dir class-dir})
    (b/jar opts)
    opts))

(defn install "Install the jar into the local Maven repository." [opts]
  (let [opts (jar opts)]
    (b/install opts)
    opts))

(defn deploy "Deploy the jar to Clojars." [opts]
  (let [{:keys [jar-file] :as opts} (jar opts)]
    ((requiring-resolve 'deps-deploy.deps-deploy/deploy)
     {:installer :remote
      :artifact  (b/resolve-path jar-file)
      :pom-file  (b/pom-path (select-keys opts [:lib :class-dir]))})
    opts))
