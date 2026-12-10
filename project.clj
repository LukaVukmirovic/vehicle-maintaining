(defproject vehicle-maintaining "0.1.0-SNAPSHOT"
  :description "FIXME: write description"
  :url "https://example.com/FIXME"
  :license {:name "EPL-2.0 OR GPL-2.0-or-later WITH Classpath-exception-2.0"
            :url "https://www.eclipse.org/legal/epl-2.0/"}
  :dependencies [[org.clojure/clojure "1.12.8"]
                 [ring/ring-jetty-adapter "1.15.6"]
                 [compojure "1.7.2"]
                 [ring/ring-json "0.5.1"]]
  :main ^:skip-aot vehicle-maintaining.core
  :repl-options {:init-ns vehicle-maintaining.core}
  :profiles {:dev     {:dependencies [[midje "1.10.10" :exclusions [org.clojure/clojure]]]
                       :plugins      [[lein-midje "3.2.1"]]}
             :uberjar {:aot :all
                       :jvm-opts ["-Dclojure.compiler.direct-linking=true"]}})

