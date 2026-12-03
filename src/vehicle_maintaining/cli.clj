(ns vehicle-maintaining.cli
  "Meni, tastatura i ekran. Sve funkcije sa side effect-om imaju !."
  (:require [clojure.string :as str]
            [vehicle-maintaining.domain :refer [add-expense-input]]
            [vehicle-maintaining.report
             :refer [summary-lines services-lines expenses-lines maintenance-lines]]))

(def menu-lines
  ["" "1) Pregled" "2) Servisi" "3) Troskovi" "4) Dodaj trosak"
   "5) Odrzavanje" "0) Izlaz"])

(def reports
  {"1" summary-lines
   "2" services-lines
   "3" expenses-lines
   "5" maintenance-lines})

(defn print-lines! [lines]
  (run! println lines))

(defn prompt! [text]
  (print text)
  (flush)
  (str/trim (or (read-line) "0")))

(defn input-add-expense! [db]
  (let [result (add-expense-input db (prompt! "mesec (yyyymm): ") (prompt! "iznos: "))]
    (println (:message result))
    (:db result)))

(defn run-menu! [initial-db]
  (loop [db initial-db]
    (print-lines! menu-lines)
    (let [choice (prompt! "izbor: ")]
      (cond
        (= choice "0")             (println "Exit")
        (= choice "4")             (recur (input-add-expense! db))
        (contains? reports choice) (do (print-lines! ((get reports choice) db))
                                       (recur db))
        :else                      (do (println "nepoznata opcija")
                                       (recur db))))))
