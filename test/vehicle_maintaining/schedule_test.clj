(ns vehicle-maintaining.schedule-test
  (:require [midje.sweet :refer :all]
            [vehicle-maintaining.schedule :as schedule]
            [vehicle-maintaining.fixtures :refer [sample-db services test-rules]]))

(tabular "classify: granice statusa"
         (fact (schedule/classify ?remaining) => ?status)
         ?remaining ?status
         -1         :overdue
         0          :soon
         999        :soon
         1000       :ok)

(facts "maintenance-status"
       (let [statuses (schedule/maintenance-status sample-db test-rules)]
         (first statuses)
         => {:service :small :last-km 110000 :next-km 120000 :remaining 10000 :status :ok}
         (second statuses) => (contains {:service :tires :next-km 110000 :status :soon})
         (last statuses) => {:service :battery :status :never-done}))

(facts "due-services"
       (map :service (schedule/due-services sample-db test-rules)) => [:tires]
       (fact (schedule/due-services sample-db [{:service :tires :every-km 4000}])
             => [(contains {:remaining -1000 :status :overdue})]))

(facts "last-km-of-type"
       (schedule/last-km-of-type services :small) => 110000
       (schedule/last-km-of-type services :battery) => nil)

(fact "service-types"
      schedule/service-types => (set (map :service schedule/maintenance-rules)))
