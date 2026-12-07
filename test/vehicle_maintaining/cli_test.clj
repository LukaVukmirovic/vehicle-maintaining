(ns vehicle-maintaining.cli-test
  (:require [midje.sweet :refer :all]
            [vehicle-maintaining.cli :as cli]
            [vehicle-maintaining.fixtures :refer [sample-db]]))

(fact (doseq [[_ f] cli/reports]
        (f sample-db) => (has every? string?)))
