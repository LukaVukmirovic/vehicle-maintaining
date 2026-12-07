(ns vehicle-maintaining.fixtures)

(def sample-db
  {:vehicle  {:brand "Toyota" :model "Corolla" :year 2015 :start-km 100000}
   :km       [{:id 1 :date "20250101" :km 100000}
              {:id 2 :date "20250601" :km 108000}]
   :services [{:id 1 :type :small :km 100000 :date "20250101" :cost 80}
              {:id 2 :type :tires :km 105000 :date "20250301" :cost 200}
              {:id 3 :type :small :km 110000 :date "20250901"}]   ; bez cene
   :expenses [{:id 1 :month "202511" :amount 100}
              {:id 2 :month "202512" :amount 50}
              {:id 3 :month "202601" :amount 30}]})

(def services (:services sample-db))
(def expenses (:expenses sample-db))

(def test-rules
  [{:service :small   :every-km 10000}
   {:service :tires   :every-km 5000}
   {:service :battery :every-km 50000}])
