(ns vehicle-maintaining.report
  (:require [clojure.string :as str]
            [vehicle-maintaining.domain
             :refer [vehicle-label km-driven total-expenses average-expense
                     last-service total-service-cost types-services
                     small-service? year-expenses top-expenses cost-per-km cost-per-km-in-year]]
            [vehicle-maintaining.schedule
             :refer [maintenance-rules maintenance-status urgent? due-services]]))


(defn service-line [{:keys [id type km date cost parts]}]
  (format "%2d  %-15s %7d km  %s  %5s  %s"
          id (name type) km date (or cost "-") (str/join ", " parts)))

(defn services-lines [{:keys [services]}]
  (conj (mapv service-line services)
        (str "Malih: " (count (types-services services :small))
             " | ostalih: " (count (filter (complement small-service?) services)))))

(defn expense-years [expenses]
  (sort (distinct (map #(subs (:month %) 0 4) expenses))))

(defn format-per-km [x]
  (if x (format "%.2f" (double x)) "-"))

(defn per-km-lines [db]
  (cons (str "Trosak po km: " (format-per-km (cost-per-km db)))
        (for [y (expense-years (:expenses db))]
          (str "  " y ": " (format-per-km (cost-per-km-in-year db (parse-long y)))))))

(defn summary-lines [{:keys [vehicle expenses services] :as db}]
  (let [{:keys [type km]} (last-service services)]
    (into [(str "Vozilo: " (vehicle-label vehicle))
           (str "Predjeno km: " (km-driven db))
           (str "Ukupni troskovi: " (total-expenses expenses))
           (str "Prosecan mesecni trosak: " (format "%.2f" (double (average-expense expenses))))
           (str "Poslednji servis: " type " " km " km")
           (str "Troskovi servisa: " (total-service-cost services))]
          (per-km-lines db))))

(defn bar [value max-value width]
  (let [n (if (pos? max-value)
            (Math/round (double (* width (/ value max-value))))
            0)]
    (apply str (repeat n "\u2588"))))

(defn expenses-chart-lines [{:keys [expenses]}]
  (let [biggest (reduce max 0 (map :amount expenses))]
    (for [{:keys [month amount]} (sort-by :month expenses)]
      (format "%s %-30s %d" month (bar amount biggest 30) amount))))

(defn expenses-lines [{:keys [expenses] :as db}]
  (vec (concat
         (expenses-chart-lines db)
         [""]
         (for [year (expense-years expenses)]
           (str year ": " (total-expenses (year-expenses expenses year))))
         ["Top 3:"]
         (for [{:keys [month amount]} (top-expenses expenses 3)]
           (str "  " month " " amount)))))

(def status-labels {:ok "OK" :soon "USKORO" :overdue "KASNI"})

(defn status-line [{:keys [service status next-km remaining due-date days-left]}]
  (if (= status :never-done)
    (format "%-15s nema podatka o servisu" (name service))
    (format "%-15s sledeci na %7d km (jos %6d km)%s  %s"
            (name service) next-km remaining
            (if due-date (format ", rok %s (%d dana)" due-date days-left) "")
            (status-labels status))))

(defn warning-lines [db]
  (let [due (due-services db maintenance-rules)]
    (when (seq due)
      [(str "Paznja: "
            (str/join ", " (for [{:keys [service status]} due]
                             (str (name service) " " (status-labels status)))))])))

(defn maintenance-lines [db]
  (let [statuses (maintenance-status db maintenance-rules)]
    (conj (mapv status-line statuses)
          (str "Hitno: " (count (filter urgent? statuses))))))
