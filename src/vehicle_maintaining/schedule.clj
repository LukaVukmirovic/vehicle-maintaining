(ns vehicle-maintaining.schedule
  "Pravila odrzavanja i racunanje sta je dospelo."
  (:require [vehicle-maintaining.domain
             :refer [last-service types-services current-km all-kms]]))

(def maintenance-rules
  [{:service :small          :every-km 10000 :every-months 12}
   {:service :big            :every-km 150000 :every-months 120}
   {:service :tires          :every-km 35000 :every-months 36}
   {:service :braking-system :every-km 25000}
   {:service :battery        :every-km 250000 :every-months 180}])

(def service-types
  (set (map :service maintenance-rules)))

(def last-km-of-type
  (comp :km last-service types-services))

(defn classify [remaining]
  (cond
    (neg? remaining)   :overdue
    (< remaining 1000) :soon
    :else              :ok))

(defn rule-status
  [current {:keys [service every-km]} services]
  (if-let [last-km (last-km-of-type services service)]
    (let [next-km   (+ last-km every-km)
          remaining (- next-km current)]
      {:service service :last-km last-km :next-km next-km
       :remaining remaining :status (classify remaining)})
    {:service service :status :never-done}))

(defn maintenance-status [db rules]
  (let [current (current-km (all-kms db))]
    (map #(rule-status current % (:services db)) rules)))

(def urgent? (comp #{:overdue :soon} :status))

(defn due-services
  [db rules]
  (filter urgent? (maintenance-status db rules)))
