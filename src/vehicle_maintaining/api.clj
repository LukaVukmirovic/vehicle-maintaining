(ns vehicle-maintaining.api
  (:require [compojure.core :refer [routes GET]]
            [compojure.route :as route]
            [ring.adapter.jetty :refer [run-jetty]]
            [ring.middleware.json :refer [wrap-json-body wrap-json-response]]
            [ring.util.response :refer [response]]
            [vehicle-maintaining.domain :as domain]
            [vehicle-maintaining.schedule :as schedule]))

(defn summary [{:keys [vehicle expenses services] :as db}]
  {
   :vehicle (domain/vehicle-label vehicle)
   :km-driven (domain/km-driven db)
   :expenses (domain/total-expenses expenses)
   :service-cost (domain/total-service-cost services)
   :total-cost (domain/total-cost db)
   })

(defn app-routes [db-atom]
  (routes
    (GET "/summary" [] (response (summary @db-atom)))
    (GET "/services" [] (response (:services @db-atom)))
    (GET "/expenses" [] (response (:expenses @db-atom)))
    (GET "/maintenance" [] (response (vec (schedule/maintenance-status @db-atom schedule/maintenance-rules))))
    (route/not-found {:error "nema rute"})
    ))

(defn handler [db-atom]
  (-> (app-routes db-atom)
      (wrap-json-body {:keywords? true})
      wrap-json-response))

(defn start-server! [db-atom port]
  (println (str "http://localhost:" port))
  (run-jetty (handler db-atom) {:port port :join? true}))