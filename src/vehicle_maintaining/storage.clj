(ns vehicle-maintaining.storage
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.pprint :refer [pprint]]))

(defprotocol VehicleStore
  (read-db [this])
  (write-db! [this db]))

(defn exists? [path]
  (.exists (io/file path)))

(defrecord EdnVehicleStore [path]
  VehicleStore
  (read-db [_]
    (when (exists? path)
      (-> path slurp edn/read-string)))
  (write-db! [_ db]
    (io/make-parents path)
    (spit path (with-out-str (pprint db)))))

(defrecord MemoryVehicleStore [state]
  VehicleStore
  (read-db [_] @state)
  (write-db! [_ db] (reset! state db)))

(defn memory-store
  ([] (memory-store nil))
  ([db] (->MemoryVehicleStore (atom db))))

(defn auto-save! [db-atom store]
  (add-watch db-atom :auto-save
             (fn [_key _atom old new]
               (when (not= old new)
                 (write-db! store new)))))