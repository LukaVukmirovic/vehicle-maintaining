(ns vehicle-maintaining.core
  (:require [vehicle-maintaining.loader :as loader]
            [vehicle-maintaining.storage :as storage]
            [vehicle-maintaining.cli :as cli]
            [vehicle-maintaining.domain :as domain]
            [vehicle-maintaining.api :as api]
            [vehicle-maintaining.report :as report])
  (:import [org.eclipse.jetty.server Server])
  (:gen-class))

(def data-file "data/db.edn")

(defn initial-db [store]
  (if-let [db (storage/read-db store)]
    (do (println "Ucitani sacuvani podaci") db)
    (loader/load-db "app-data")))

(defn -main [& args]
  (let [store   (storage/->EdnVehicleStore data-file)
        db-atom (atom (initial-db store))]
    (set-validator! db-atom domain/valid-db?)
    (storage/auto-save! db-atom store)
    (cli/print-lines! (report/warning-lines @db-atom))
    (case (first args)
      "api" (api/start-server! db-atom 3000 true)
      "cli" (cli/run-menu! db-atom)
      (let [^Server server (api/start-server! db-atom 3000 false)]
        (try
          (cli/run-menu! db-atom)
          (finally
            (.stop server)
            (println "API zaustavljen")))))))

;vehicle-maintaining % lein run cli
;Ucitani sacuvani podaci
;! Paznja: small USKORO

;1) Pregled
;2) Servisi
;3) Troskovi
;4) Dodaj trosak
;5) Odrzavanje
;6) Dodaj servis
;0) Izlaz
;izbor: