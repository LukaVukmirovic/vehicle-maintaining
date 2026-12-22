(ns vehicle-maintaining.schedule
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [vehicle-maintaining.dates :as dates]
            [vehicle-maintaining.domain
             :refer [last-service types-services current-km all-kms]]))

(defn valid-rule?
  [{:keys [service every-km]}]
  (and (keyword? service)
       (int? every-km)
       (pos? every-km)))

(defn validate-rules
  [rules]
  (let [invalid (remove valid-rule? rules)]
    (if (empty? invalid)
      rules
      (throw (ex-info "Neispravna pravila odrzavanja" {:invalid (vec invalid)})))))

(defn load-rules
  [resource-name]
  (if-let [resource (io/resource resource-name)]
    (validate-rules (edn/read-string (slurp resource)))
    (throw (ex-info "Nije pronadjen fajl sa pravilima" {:resource resource-name}))))

(def maintenance-rules (load-rules "rules.edn"))

(def service-types
  (set (map :service maintenance-rules)))

(defn classify [remaining]
  (cond
    (neg? remaining)   :overdue
    (< remaining 1000) :soon
    :else              :ok))

(defn classify-days [days]
  (cond
    (neg? days) :overdue
    (< days 30) :soon
    :else       :ok))

(def severity {:ok 0 :soon 1 :overdue 2})

(defn worst [a b]
  (max-key severity a b))

(defn rule-status [current today {:keys [service every-km every-months]} services]
  (if-let [last-done (last-service (types-services services service))]
    (let [next-km     (+ (:km last-done) every-km)
          remaining   (- next-km current)
          due-date    (when every-months
                        (dates/plus-months (dates/parse-date (:date last-done)) every-months))
          days-left   (when due-date (dates/days-between today due-date))
          time-status (if days-left (classify-days days-left) :ok)]
      (cond-> {:service   service
               :last-km   (:km last-done)
               :next-km   next-km
               :remaining remaining
               :status    (worst (classify remaining) time-status)}
              due-date (assoc :due-date (str due-date) :days-left days-left)))
    {:service service :status :never-done}))

(defn maintenance-status
  ([db rules]
   (maintenance-status db rules (dates/today)))
  ([db rules today]
   (let [current (current-km (all-kms db))]
     (map #(rule-status current today % (:services db)) rules))))

(def urgent? (comp #{:overdue :soon} :status))

(defn due-services
  [db rules]
  (filter urgent? (maintenance-status db rules)))
