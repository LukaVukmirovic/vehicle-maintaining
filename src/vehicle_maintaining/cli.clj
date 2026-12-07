(ns vehicle-maintaining.cli
  (:require [clojure.string :as str]
            [vehicle-maintaining.domain :as domain]
            [vehicle-maintaining.report :as report]
            [vehicle-maintaining.schedule :as schedule]))

(def menu-lines
  ["" "1) Pregled" "2) Servisi" "3) Troskovi" "4) Dodaj trosak"
   "5) Odrzavanje" "6) Dodaj servis" "0) Izlaz"])

(def reports
  {"1" report/summary-lines
   "2" report/services-lines
   "3" report/expenses-lines
   "5" report/maintenance-lines})

(defn print-lines! [lines]
  (run! println lines))

(defn prompt! [text]
  (print text)
  (flush)
  (str/trim (or (read-line) "0")))

(defn input-add-expense! [db]
  (let [result (domain/add-expense-input db (prompt! "mesec (yyyymm): ") (prompt! "iznos: "))]
    (println (:message result))
    (:db result)))

(defn input-add-service! [db]
  (println "tipovi:" (str/join ", " (map name (sort schedule/service-types))))
  (let [service-type (prompt! "tip: ")
        km           (prompt! "kilometraza: ")
        date         (prompt! "datum (yyyymmdd): ")
        cost         (prompt! "cena (enter = prazno): ")
        parts        (prompt! "delovi, odvojeni zarezom (enter = prazno): ")
        result       (domain/add-service-input db schedule/service-types
                                               {:type service-type :km km :date date
                                                :cost cost :parts parts})]
    (println (:message result))
    (:db result)))

(defn run-menu! [initial-db]
  (loop [db initial-db]
    (print-lines! menu-lines)
    (let [choice (prompt! "izbor: ")]
      (cond
        (= choice "0") (do (println "Exit") db)
        (= choice "4")             (recur (input-add-expense! db))
        (= choice "6") (recur (input-add-service! db))
        (contains? reports choice) (do (print-lines! ((get reports choice) db))
                                       (recur db))
        :else                      (do (println "nepoznata opcija")
                                       (recur db))))))
