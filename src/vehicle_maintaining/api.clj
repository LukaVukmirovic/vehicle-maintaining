(ns vehicle-maintaining.api
  (:require [compojure.core :refer [routes GET POST]]
            [compojure.route :as route]
            [ring.adapter.jetty :refer [run-jetty]]
            [ring.middleware.json :refer [wrap-json-body wrap-json-response]]
            [ring.util.response :refer [response status]]
            [vehicle-maintaining.domain :as domain]
            [vehicle-maintaining.schedule :as schedule]
            [vehicle-maintaining.state :as state]
            [clojure.string :as str]))

(defn summary [{:keys [vehicle expenses services] :as db}]
  {
   :vehicle (domain/vehicle-label vehicle)
   :km-driven (domain/km-driven db)
   :expenses (domain/total-expenses expenses)
   :service-cost (domain/total-service-cost services)
   :total-cost (domain/total-cost db)
   :cost-per-km (some-> (domain/cost-per-km db) double)
   })

(defn ->input-string [v]
  (cond
    (nil? v)        ""
    (sequential? v) (str/join "," v)
    :else           (str v)))

(defn body->input [body fields]
  (into {} (for [k fields] [k (->input-string (get body k))])))

(defn input-response [{:keys [changed? message]}]
  (if changed?
    (-> (response {:message message}) (status 201))
    (-> (response {:error message}) (status 400))))

(defn app-routes [db-atom]
  (routes
    (GET "/summary" [] (response (summary @db-atom)))
    (GET "/services" [] (response (:services @db-atom)))
    (GET "/expenses" [] (response (:expenses @db-atom)))
    (GET "/maintenance/due" []
      (response (vec (schedule/due-services @db-atom schedule/maintenance-rules))))
    (GET "/maintenance" [] (response (vec (schedule/maintenance-status @db-atom schedule/maintenance-rules))))
    (POST "/expenses" {body :body}
      (let [{:keys [month amount]} (body->input body [:month :amount])]
        (input-response
          (state/apply-input! db-atom domain/add-expense-input month amount))))
    (POST "/services" {body :body}
      (input-response
        (state/apply-input! db-atom domain/add-service-input schedule/service-types
                            (body->input body [:type :km :date :cost :parts]))))
    (route/not-found {:error "nema rute"})
    ))

(defn handler [db-atom]
  (-> (app-routes db-atom)
      (wrap-json-body {:keywords? true})
      wrap-json-response))

(defn start-server! [db-atom port join?]
  (println (str "http://localhost:" port))
  (run-jetty (handler db-atom) {:port port :join? join?}))