(ns vehicle-maintaining.cli
  (:require [clojure.string :as str]
            [vehicle-maintaining.domain :as domain]
            [vehicle-maintaining.report :as report]
            [vehicle-maintaining.schedule :as schedule]
            [vehicle-maintaining.state :as state]))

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

(defn apply-input! [db-atom f & args]
  (println (:message (apply state/apply-input! db-atom f args))))

(defn input-add-expense! [db-atom]
  (apply-input! db-atom domain/add-expense-input
                (prompt! "mesec (yyyymm): ")
                (prompt! "iznos: ")))

(defn input-add-service! [db-atom]
  (println "tipovi:" (str/join ", " (map name (sort schedule/service-types))))
  (let [service-type (prompt! "tip: ")
        km           (prompt! "kilometraza: ")
        date         (prompt! "datum (yyyymmdd): ")
        cost         (prompt! "cena (enter = prazno): ")
        parts        (prompt! "delovi, odvojeni zarezom (enter = prazno): ")]
    (apply-input! db-atom domain/add-service-input schedule/service-types
                  {:type service-type :km km :date date :cost cost :parts parts})))


(defn run-menu! [db-atom]
  (loop []
    (print-lines! menu-lines)
    (let [choice (prompt! "izbor: ")]
      (cond
        (= choice "0")             (println "Exit")
        (= choice "4")             (do (input-add-expense! db-atom) (recur))
        (= choice "6")             (do (input-add-service! db-atom) (recur))
        (contains? reports choice) (do (print-lines! ((get reports choice) @db-atom))
                                       (recur))
        :else                      (do (println "nepoznata opcija") (recur))))))


