(ns vehicle-maintaining.loader
  "Ucitavanje podataka iz XML i CSV fajlova u db mapu."
  (:require [clojure.xml :as xml]
            [clojure.string :as str]))

(defn element->map
     [element]
     (merge (:attrs element)
            (into {} (map (juxt :tag (comp first :content)) (:content element)))))

(defn ->vehicle [m]
     {:brand (:brand m)
      :model (:model m)
      :year (parse-long (:year m))
      :start-km (parse-long (:start-km m))})

(defn ->km-reading [m]
     {:id (parse-long (:id m))
      :date (:date m)
      :km (parse-long (:value m))})

(defn ->service [m]
     {:id   (parse-long (:id m))
      :type (keyword (:type m))
      :km   (parse-long (:km m))
      :date (:date m)})

(defn ->expense [m]
     {:id (parse-long (:id m))
      :month (:da-mo m)
      :amount (parse-long (:expense m))})

(defn xml-children [path]
     (map element->map (:content (xml/parse path))))

(defn parse-csv [text]
     (->> (str/split-lines text)
          (drop 1)
          (map #(str/split % #","))))

(defn ->service-cost [[id cost parts]]
     {:service-id (parse-long id)
      :cost (parse-long cost)
      :parts (str/split parts #";")})

(defn load-service-cost [path]
     (map ->service-cost (parse-csv (slurp path))))

(defn index-by [k coll]
     (into {} (map (juxt k identity) coll)))

(defn attach-costs [services costs]
     (let [by-id (index-by :service-id costs)]
          (mapv #(merge % (select-keys (get by-id (:id %)) [:cost :parts]))
                services)))

(defn load-db
     "Učitava sve XML u db mapu."
     [dir]
     {:vehicle  (->vehicle (element->map (xml/parse (str dir "/vehicle.xml"))))
      :km       (mapv ->km-reading (xml-children (str dir "/km.xml")))
      :services (attach-costs (mapv ->service    (xml-children (str dir "/services.xml")))
                              (load-service-cost (str dir "/service-cost.csv")))
      :expenses (mapv ->expense    (xml-children (str dir "/xpenses.xml")))})
