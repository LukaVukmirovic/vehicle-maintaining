(ns vehicle-maintaining.core
  (:require [vehicle-maintaining.loader :as loader]
            [vehicle-maintaining.storage :as storage]
            [vehicle-maintaining.cli :as cli]
            [vehicle-maintaining.domain :as domain]
            [vehicle-maintaining.api :as api])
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
    (case (first args)
      "api" (api/start-server! db-atom 3000 true)
      "cli" (cli/run-menu! db-atom)
      (let [server (api/start-server! db-atom 3000 false)]
        (try
          (cli/run-menu! db-atom)
          (finally
            (.stop server)
            (println "API zaustavljen")))))))

;;curl -i -X POST http://localhost:3000/services \
;;  -H "Content-Type: application/json" \
;;  -d '{"type":"small","date":"20260701"}'
;;HTTP/1.1 400 Bad Request
;;Server: Jetty(12.1.14)
;;Date: Thu, 10 Dec 2026 14:21:06 GMT
;;Content-Type: application/json;charset=utf-8
;;Content-Length: 50
;;
;;{"error":"greska: kilometraza mora biti ceo broj"}%

;;curl -i -X POST http://localhost:3000/services \
;;  -H "Content-Type: application/json" \
;;  -d '{"type":"small","km":161000,"date":"20260701","cost":95,"parts":["ulje","filter ulja"]}'
;;HTTP/1.1 201 Created
;;Server: Jetty(12.1.14)
;;Date: Thu, 10 Dec 2026 14:24:16 GMT
;;Content-Type: application/json;charset=utf-8
;;Content-Length: 49
;;
;;{"message":"servis dodat: #6 small na 161000 km"}%