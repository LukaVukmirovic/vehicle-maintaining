(ns vehicle-maintaining.domain-test
  (:require [midje.sweet :refer :all]
            [vehicle-maintaining.domain :as domain]
            [vehicle-maintaining.fixtures :refer [sample-db services expenses]]))

(tabular (fact (domain/current-km ?kms) => ?expected)
         ?kms     ?expected
         [1 5 3]  5
         [7]      7
         []       0)

(facts "km-driven"
       (fact (domain/current-km (domain/all-kms sample-db)) => 110000
             (domain/km-driven sample-db) => 10000))

(fact "vehicle-label"
      (domain/vehicle-label (:vehicle sample-db)) => "Toyota Corolla (2015)")

(facts "troskovi"
       (domain/total-expenses expenses) => 180
       (domain/average-expense expenses) => 60
       (fact (domain/average-expense [{:amount 1} {:amount 2}]) => 3/2
             (double (domain/average-expense [{:amount 1} {:amount 2}])) => (roughly 1.5))
       (fact (domain/average-expense []) => 0))

(facts "troskovi po godini"
       (domain/total-expenses (domain/year-expenses expenses "2025")) => 150
       (domain/total-expenses (domain/year-expenses expenses "2026")) => 30
       (map :amount (domain/top-expenses expenses 2)) => [100 50])

(facts "cene servisa"
       (fact (domain/total-service-cost services) => 280)
       (domain/total-cost sample-db) => 460)

(facts "upiti nad servisima"
       (domain/last-service services) => (contains {:id 3})
       (map :id (domain/types-services services :small)) => (just [1 3])
       (domain/had-service? services :tires) => true
       (domain/had-service? services :battery) => false
       (domain/small-service? (first services)) => truthy
       (filter (complement domain/small-service?) services)
       => (just [(contains {:type :tires})]))

(facts "next-id"
       (domain/next-id services) => 4
       (domain/next-id []) => 1)

(facts "add-service vraca novi db"
       (let [db2 (domain/add-service sample-db {:type :battery :km 111000 :date "20251001"})
             db3 (domain/add-service sample-db {:type :tires :km 112000 :date "20251101"} "zimske")]
         (count (:services db2)) => 4
         (last (:services db2)) => {:id 4 :type :battery :km 111000 :date "20251001"}
         (last (:services db3)) => (contains {:note "zimske"})
         (fact (count (:services sample-db)) => 3)))

(facts "add-expense"
       (let [db2 (domain/add-expense sample-db "202602" 70)]
         (last (:expenses db2)) => {:id 4 :month "202602" :amount 70}
         (domain/total-expenses (:expenses db2)) => 250
         (domain/total-expenses (:expenses sample-db)) => 180))

(facts "check-expense-input"
       (domain/check-expense-input expenses "202605" "200") => {:month "202605" :amount 200}
       (domain/check-expense-input expenses "2026-05" "200") => (contains {:error string?})
       (domain/check-expense-input expenses "202605" "abc")  => (contains {:error string?})
       (domain/check-expense-input expenses "202605" "-5")   => (contains {:error string?})
       (domain/check-expense-input expenses "2026O5" "200")  => (contains {:error string?})
       (fact (domain/check-expense-input expenses "202511" "10")
             => {:error "trosak za 202511 vec postoji"}))

(facts "add-expense-input"
       (fact (let [{:keys [db message]} (domain/add-expense-input sample-db "202602" "70")]
               (count (:expenses db)) => 4
               message => "trosak dodat. ukupno: 250"))
       (fact (let [{:keys [db message]} (domain/add-expense-input sample-db "202511" "10")]
               db => sample-db
               message => (contains "greska"))))
