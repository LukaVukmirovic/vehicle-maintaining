(ns vehicle-maintaining.storage-test
  (:require [midje.sweet :refer :all]
            [vehicle-maintaining.storage :as storage]
            [vehicle-maintaining.fixtures :refer [sample-db]]))

(facts "EdnVehicleStore"
       (let [file  (java.io.File/createTempFile "vehicle-db" ".edn")
             store (storage/->EdnVehicleStore (.getPath file))]
         (.deleteOnExit file)
         (storage/write-db! store sample-db)
         (fact "sta je upisano se cita"
               (storage/read-db store) => sample-db))
       (fact "nil"
             (storage/read-db (storage/->EdnVehicleStore "nema/ovog.edn")) => nil))

(facts "MemoryVehicleStore"
       (let [store (storage/memory-store)]
         (storage/read-db store) => nil
         (storage/write-db! store sample-db)
         (storage/read-db store) => sample-db))

(facts "auto-save!"
       (let [store   (storage/memory-store)
             db-atom (atom sample-db)]
         (storage/auto-save! db-atom store)
         (swap! db-atom update :expenses conj {:id 4 :month "202602" :amount 70})
         (count (:expenses (storage/read-db store))) => 4))
