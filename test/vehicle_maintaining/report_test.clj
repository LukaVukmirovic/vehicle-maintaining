(ns vehicle-maintaining.report-test
  (:require [midje.sweet :refer :all]
            [vehicle-maintaining.report :as report]
            [vehicle-maintaining.schedule :as schedule]
            [vehicle-maintaining.fixtures :refer [sample-db expenses]]))

(facts "izvestaji su cisti podaci"
       (first (report/summary-lines sample-db)) => "Vozilo: Toyota Corolla (2015)"
       (report/summary-lines sample-db) => (contains ["Predjeno km: 10000"])
       (report/expenses-lines sample-db)
       => ["2025: 150" "2026: 30" "Top 3:" "  202511 100" "  202512 50" "  202601 30"]
       (count (report/services-lines sample-db)) => 4
       (report/expense-years expenses) => ["2025" "2026"])

(facts "maintenance-lines"
       (fact "red po pravilu + red 'Hitno'"
             (count (report/maintenance-lines sample-db))
             => (inc (count schedule/maintenance-rules)))
       (fact "servis koji nikad nije radjen"
             (report/status-line {:service :big :status :never-done})
             => (contains "nema podatka")))
