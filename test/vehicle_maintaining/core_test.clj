(ns vehicle-maintaining.core-test
  (:require [midje.sweet :refer :all]
            [vehicle-maintaining.loader :refer :all]
            [vehicle-maintaining.domain :refer :all]
            [vehicle-maintaining.schedule :refer :all]
            [vehicle-maintaining.report :refer :all]
            [vehicle-maintaining.cli :refer :all]))

(def sample-db
  {:vehicle  {:brand "Toyota" :model "Corolla" :year 2015 :start-km 100000}
   :km       [{:id 1 :date "20250101" :km 100000}
              {:id 2 :date "20250601" :km 108000}]
   :services [{:id 1 :type :small :km 100000 :date "20250101" :cost 80}
              {:id 2 :type :tires :km 105000 :date "20250301" :cost 200}
              {:id 3 :type :small :km 110000 :date "20250901"}]
   :expenses [{:id 1 :month "202511" :amount 100}
              {:id 2 :month "202512" :amount 50}
              {:id 3 :month "202601" :amount 30}]})

(def services (:services sample-db))
(def expenses (:expenses sample-db))

(facts "XML element -> mapa"
       (element->map
         {:tag     :km
          :attrs   {:id "1"}
          :content [{:tag :date  :attrs nil :content ["20250416"]}
                    {:tag :value :attrs nil :content ["136000"]}]})
       => {:id "1" :date "20250416" :value "136000"})

(facts "text -> string"
       (->vehicle {:brand "Toyota" :model "Corolla" :year "2015" :start-km "136000"})
       => {:brand "Toyota" :model "Corolla" :year 2015 :start-km 136000}

       (->service {:id "2" :type "tires" :km "139000" :date "20250712"})
       => {:id 2 :type :tires :km 139000 :date "20250712"}

       (->expense {:id "1" :da-mo "202504" :expense "130"})
       => {:id 1 :month "202504" :amount 130})

(facts "CSV"
       (fact "zaglavlje se preskace, red se deli na polja"
             (parse-csv "a,b\n1,2\n3,4") => [["1" "2"] ["3" "4"]])
       (fact "delovi se dele po ;"
             (->service-cost ["1" "85" "ulje;filter"])
             => {:service-id 1 :cost 85 :parts ["ulje" "filter"]}))

(facts "index-by i attach-costs"
       (index-by :id [{:id 1 :a 1} {:id 2}]) => {1 {:id 1 :a 1} 2 {:id 2}}
       (fact "servis bez reda u CSV-u ostaje nepromenjen"
             (attach-costs [{:id 1} {:id 2}]
                                [{:service-id 1 :cost 85 :parts ["ulje"]}])
             => [{:id 1 :cost 85 :parts ["ulje"]} {:id 2}]))

(tabular "current-km uzima najveci broj"
         (fact (current-km ?kms) => ?expected)
         ?kms     ?expected
         [1 5 3]  5
         [7]      7
         []       0)

(facts "km-driven"
       (fact "servis na 110000 je veci od poslednjeg ocitavanja (108000)"
             (current-km (all-kms sample-db)) => 110000
             (km-driven sample-db) => 10000))

(facts "troskovi"
       (total-expenses expenses) => 180
       (average-expense expenses) => 60
       (fact "prosek je tacan razlomak (Ratio)"
             (average-expense [{:amount 1} {:amount 2}]) => 3/2
             (double (average-expense [{:amount 1} {:amount 2}])) => (roughly 1.5))
       (fact "prazna lista ne deli nulom"
             (average-expense []) => 0))

(facts "troskovi po godini i top"
       (total-expenses (year-expenses expenses "2025")) => 150
       (total-expenses (year-expenses expenses "2026")) => 30
       (map :amount (top-expenses expenses 2)) => [100 50])

(facts "cene servisa"
       (fact "servis bez cene se broji kao 0"
             (total-service-cost services) => 280)
       (total-cost sample-db) => 460)

(facts "upiti nad servisima"
       (last-service services) => (contains {:id 3})
       (map :id (types-services services :small)) => (just [1 3])
       (had-service? services :tires) => true
       (had-service? services :battery) => false
       (small-service? (first services)) => truthy
       (filter (complement small-service?) services) => (just [(contains {:type :tires})]))

(facts "next-id"
       (next-id services) => 4
       (next-id []) => 1)

(facts "add-service vraca novi db"
       (let [db2 (add-service sample-db {:type :battery :km 111000 :date "20251001"})
             db3 (add-service sample-db {:type :tires :km 112000 :date "20251101"} "zimske")]
         (count (:services db2)) => 4
         (last (:services db2)) => {:id 4 :type :battery :km 111000 :date "20251001"}
         (last (:services db3)) => (contains {:note "zimske"})
         (fact "originalni db nije promenjen"
               (count (:services sample-db)) => 3)))

(facts "add-expense"
       (let [db2 (add-expense sample-db "202602" 70)]
         (last (:expenses db2)) => {:id 4 :month "202602" :amount 70}
         (total-expenses (:expenses db2)) => 250
         (total-expenses (:expenses sample-db)) => 180))

(fact "vehicle-label"
      (vehicle-label (:vehicle sample-db)) => "Toyota Corolla (2015)")

(facts "load-db nad app-data"
       (let [db (load-db "app-data")]
         (get-in db [:vehicle :brand]) => "Toyota"
         (:services db) => (n-of map? 5)
         (fact "svaki tip servisa iz XML-a postoji u service-types"
               (map :type (:services db)) => (has every? service-types))))

(facts "check-expense-input"
       (check-expense-input expenses "202605" "200") => {:month "202605" :amount 200}
       (check-expense-input expenses "2026-05" "200") => (contains {:error string?})
       (check-expense-input expenses "202605" "abc")  => (contains {:error string?})
       (check-expense-input expenses "202605" "-5")   => (contains {:error string?})
       (check-expense-input expenses "2026O5" "200")  => (contains {:error string?})
       (fact "mesec koji vec postoji se odbija"
             (check-expense-input expenses "202511" "10")
             => {:error "trosak za 202511 vec postoji"}))

(facts "add-expense-input"
       (fact "ispravno: novi db + poruka"
             (let [{:keys [db message]} (add-expense-input sample-db "202602" "70")]
               (count (:expenses db)) => 4
               message => "trosak dodat. ukupno: 250"))
       (fact "neispravno: isti db, poruka o gresci"
             (let [{:keys [db message]} (add-expense-input sample-db "202511" "10")]
               db => sample-db
               message => (contains "greska"))))

(facts "izvestaji"
       (first (summary-lines sample-db)) => "Vozilo: Toyota Corolla (2015)"
       (summary-lines sample-db) => (contains ["Predjeno km: 10000"])
       (expenses-lines sample-db)
       => ["2025: 150" "2026: 30" "Top 3:" "  202511 100" "  202512 50" "  202601 30"]
       (count (services-lines sample-db)) => 4
       (expense-years expenses) => ["2025" "2026"])

(fact "svaka opcija iz reports vraca vektor stringova"
      (doseq [[_ f] reports]
        (f sample-db) => (has every? string?)))