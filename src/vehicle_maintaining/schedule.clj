(ns vehicle-maintaining.schedule
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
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
