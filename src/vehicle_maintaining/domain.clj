(ns vehicle-maintaining.domain
  (:require [clojure.string :as str]
            [vehicle-maintaining.macros :refer [if-valid]]
            [vehicle-maintaining.dates :as dates]))

(defn vehicle-label [{:keys [brand model year]}]
     (str brand " " model " (" year ")"))

(defn current-km
     [kms]
     (reduce max 0 kms))

(defn all-kms
     [{:keys [km services]}]
     (concat (map :km km) (map :km services)))

(defn km-driven
     [{:keys [vehicle] :as db}]
     (- (current-km (all-kms db)) (:start-km vehicle)))

(defn total-expenses [expenses]
     (reduce + 0 (map :amount expenses)))

(defn next-id [coll]
     (inc (reduce max 0 (map :id coll))))

(defn average-expense [expenses]
     (if (empty? expenses)
          0
          (/ (total-expenses expenses) (count expenses))))

(defn add-service
     ([db service] (add-service db service nil))
     ([db service note]
      (let [with-id (assoc service :id (next-id (:services db)))
            with-note (if note (assoc with-id :note note) with-id)]
           (update db :services conj with-note))))

(defn add-expense
     [db month amount]
     (update db :expenses conj {:id (next-id (:expenses db))
                                :month month
                                :amount amount}))

(defn last-service [services]
     (last (sort-by :km services)))

(defn top-expenses [expenses n]
     (->> expenses
          (sort-by :amount >)
          (take n)))

(defn year-expenses [expenses year]
     (filter #(str/starts-with? (:month %) year) expenses))

(defn total-service-cost [services]
     (apply + (map #(:cost % 0) services)))

(defn total-cost [{:keys [expenses services]}]
     (+ (total-expenses expenses) (total-service-cost services)))

(defn service-type? [t service]
     (= t (:type service)))

(def small-service? (partial service-type? :small))

(defn types-services [services t]
     (filter (partial service-type? t) services))

(defn check-expense-input [expenses month amount-str]
  (let [amount (parse-long amount-str)]
    (cond
      (not (dates/valid-month? month))      {:error "mesec mora biti ispravan, YYYYMM"}
      (some #(= month (:month %)) expenses) {:error (str "trosak za " month " vec postoji")}
      (nil? amount)                         {:error "mora biti ceo broj"}
      (neg? amount)                         {:error "ne sme biti negativna vrednost"}
      :else                                 {:month month :amount amount})))

(defn add-expense-input [db month amount-str]
  (if-valid [result (check-expense-input (:expenses db) month amount-str)] error
    (let [db2 (add-expense db (:month result) (:amount result))]
      {:db      db2
       :message (str "trosak dodat. ukupno: " (total-expenses (:expenses db2)))})
    {:db db :message (str "greska: " error)}))

(defn check-service-input
  [allowed-types {:keys [type km date cost parts]}]
  (let [service-type (keyword type)
        km-num       (parse-long km)
        cost-num     (when-not (str/blank? cost) (parse-long cost))]
    (cond
      (not (contains? allowed-types service-type))
      {:error (str "nepoznat tip, dozvoljeni: " (str/join ", " (map name (sort allowed-types))))}

      (nil? km-num)                        {:error "kilometraza mora biti ceo broj"}
      (not (pos? km-num))                  {:error "kilometraza mora biti veca od 0"}
      (not (dates/valid-date? date))       {:error "datum mora biti ispravan, YYYYMMDD"}
      (and (not (str/blank? cost)) (nil? cost-num))
      {:error "cena mora biti ceo broj ili prazno"}
      (and cost-num (neg? cost-num))       {:error "cena ne sme biti negativna"}

      :else
      (cond-> {:type service-type :km km-num :date date}
              cost-num                   (assoc :cost cost-num)
              (not (str/blank? parts))   (assoc :parts (mapv str/trim (str/split parts #",")))))))

(defn add-service-input [db allowed-types input]
  (if-valid [result (check-service-input allowed-types input)] error
    (let [db2     (add-service db result)
          service (last (:services db2))]
      {:db      db2
       :message (str "servis dodat: #" (:id service) " " (name (:type service))
                     " na " (:km service) " km")})
    {:db db :message (str "greska: " error)}))

(defn unique-ids?  [coll]
  (or (empty? coll) (apply distinct? (map :id coll))))

(defn valid-db? [{:keys [km services expenses]}]
  (and (every? (comp pos-int? :km) km)
       (every? (comp pos-int? :km) services)
       (every? (comp nat-int? :amount) expenses)
       (unique-ids? km)
       (unique-ids? services)
       (unique-ids? expenses)))

(defn cost-per-km [db]
  (let [km (km-driven db)]
    (when (pos? km)
      (/ (total-cost db) km))))

(defn year-of [date-str]
  (parse-long (subs date-str 0 4)))

(defn km-until-year [db year]
  (->> (concat (:km db) (:services db))
       (filter #(<= (year-of (:date %)) year))
       (map :km)
       (reduce max (get-in db [:vehicle :start-km]))))

(defn km-in-year [db year]
  (- (km-until-year db year) (km-until-year db (dec year))))

(defn cost-in-year [db year]
  (+ (total-expenses (year-expenses (:expenses db) (str year)))
     (total-service-cost (filter #(= year (year-of (:date %))) (:services db)))))

(defn cost-per-km-in-year [db year]
  (let [km (km-in-year db year)]
    (when (pos? km)
      (/ (cost-in-year db year) km))))