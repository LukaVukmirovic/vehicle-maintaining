(ns vehicle-maintaining.storage
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.pprint :refer [pprint]]))

(defn exists? [path]
  (.exists (io/file path)))

(defn save-db!
  [path db]
  (io/make-parents path)
  (spit path (with-out-str (pprint db))))

(defn load-db-file
  [path]
  (edn/read-string (slurp path)))

(defn auto-save! [db-atom path]
  (add-watch db-atom :auto-save
             (fn [_key _atom old new]
                  (when (not= old new)
                    (save-db! path new)))))