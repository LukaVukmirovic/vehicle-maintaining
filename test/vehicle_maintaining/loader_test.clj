(ns vehicle-maintaining.loader-test
  (:require [midje.sweet :refer :all]
            [vehicle-maintaining.loader :as loader]
            [vehicle-maintaining.schedule :as schedule]))

(facts "XML element -> mapa"
       (loader/element->map
         {:tag     :km
          :attrs   {:id "1"}
          :content [{:tag :date  :attrs nil :content ["20250416"]}
                    {:tag :value :attrs nil :content ["136000"]}]})
       => {:id "1" :date "20250416" :value "136000"})

(facts "konverteri: stringovi iz XML-a postaju brojevi i keyword-i"
       (loader/->vehicle {:brand "Toyota" :model "Corolla" :year "2015" :start-km "136000"})
       => {:brand "Toyota" :model "Corolla" :year 2015 :start-km 136000}

       (loader/->service {:id "2" :type "tires" :km "139000" :date "20250712"})
       => {:id 2 :type :tires :km 139000 :date "20250712"}

       (loader/->expense {:id "1" :da-mo "202504" :expense "130"})
       => {:id 1 :month "202504" :amount 130})

(facts "CSV"
       (fact (loader/parse-csv "a,b\n1,2\n3,4") => [["1" "2"] ["3" "4"]])
       (fact (loader/->service-cost ["1" "85" "ulje;filter"])
             => {:service-id 1 :cost 85 :parts ["ulje" "filter"]}))

(facts "index-by i attach-costs"
       (loader/index-by :id [{:id 1 :a 1} {:id 2}]) => {1 {:id 1 :a 1} 2 {:id 2}}
       (fact (loader/attach-costs [{:id 1} {:id 2}]
                                  [{:service-id 1 :cost 85 :parts ["ulje"]}])
             => [{:id 1 :cost 85 :parts ["ulje"]} {:id 2}]))

(facts "load-db nad app-data"
       (let [db (loader/load-db "app-data")]
         (get-in db [:vehicle :brand]) => "Toyota"
         (:services db) => (n-of map? 5)
         (fact (map :type (:services db)) => (has every? schedule/service-types))))
