(ns vehicle-maintaining.core
  (:require [vehicle-maintaining.loader :as loader]
            [vehicle-maintaining.storage :as storage]
            [vehicle-maintaining.cli :as cli]
            [vehicle-maintaining.domain :as domain])
  (:gen-class))

(def data-file "data/db.edn")

(defn initial-db
  "Ako postoji sačuvan db, učitaj ga; inače uvezi početne podatke iz XML-a."
  []
  (if (storage/exists? data-file)
    (do (println "Ucitano iz" data-file)
        (storage/load-db-file data-file))
    (do (println "Prvo pokretanje: uvoz iz app-data/")
        (loader/load-db "app-data"))))

(defn -main [& args]
  (let [db-atom (atom (initial-db))]
    (set-validator! db-atom domain/valid-db?)
    (storage/auto-save! db-atom data-file)
    (cli/run-menu! db-atom)))
