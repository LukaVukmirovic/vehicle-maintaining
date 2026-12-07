(ns vehicle-maintaining.storage-test
  (:require [midje.sweet :refer :all]
            [vehicle-maintaining.storage :as storage]
            [vehicle-maintaining.fixtures :refer [sample-db]]))

(facts "save-db! i load-db-file"
       (let [file (java.io.File/createTempFile "vehicle-db" ".edn")
             path (.getPath file)]
         (.deleteOnExit file)
         (storage/save-db! path sample-db)
         (fact "sta se upise, to se i procita"
               (storage/load-db-file path) => sample-db)
         (fact "fajl postoji posle upisa"
               (storage/exists? path) => true)))

(fact "exists? za nepostojeci fajl"
      (storage/exists? "nema/ovog/fajla.edn") => false)
