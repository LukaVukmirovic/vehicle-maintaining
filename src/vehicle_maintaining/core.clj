(ns vehicle-maintaining.core
     (:require [clojure.xml :as xml]
               [clojure.string :as str])
     (:gen-class))

(def service-types #{:small :big :battery :braking-system :tires})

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

(defn vehicle-label [{:keys [brand model year]}]
     (str brand " " model " (" year ")"))

(defn current-km
     [kms]
     (reduce max 0 kms))

(defn all-kms
     [{:keys [km services]}]
     (concat (map :km km) (map :km services)))

(defn km-driven
     [{:keys [vehicle] :as db}]
     (- (current-km (all-kms db)) (:start-km vehicle)))

(defn total-expenses [expenses]
     (reduce + 0 (map :amount expenses)))

(defn next-id [coll]
     (inc (reduce max 0 (map :id coll))))

(defn average-expense [expenses]
     (if (empty? expenses)
          0
          (/ (total-expenses expenses) (count expenses))))

(defn add-service
     ([db service] (add-service db service nil))
     ([db service note]
      (let [with-id (assoc service :id (next-id (:services db)))
            with-note (if note (assoc with-id :note note) with-id)]
           (update db :services conj with-note))))

(defn add-expense
     [db month amount]
     (update db :expenses conj {:id (next-id (:expenses db))
                                :month month
                                :amount amount}))

(defn last-service [services]
     (last (sort-by :km services)))

(defn top-expenses [expenses n]
     (->> expenses
          (sort-by :amount >)
          (take n)))

(defn year-expenses [expenses year]
     (filter #(str/starts-with? (:month %) year) expenses))

(defn had-service? [services t]
                   (boolean (some #(= t (:type %)) services)))

(defn total-service-cost [services]
     (apply + (map #(:cost % 0) services)))

(defn total-cost [{:keys [expenses services]}]
     (+ (total-expenses expenses) (total-service-cost services)))

(defn service-type? [t service]
     (= t (:type service)))

(def small-service? (partial service-type? :small))

(defn types-services [services t]
     (filter (partial service-type? t) services))

(def small-service-interval 10000)

(defn next-small [services t interval]
     (let [last-km (:km (last-service (types-services services t)))]
          (rest (iterate #(+ % interval) last-km))))

(defn summary-lines [{:keys [vehicle expenses services] :as db}]
  (let [{:keys [type km]} (last-service services)]
    [(str "Vozilo: " (vehicle-label vehicle))
     (str "Predjeno km: " (km-driven db))
     (str "Ukupni troskovi: " (total-expenses expenses))
     (str "Prosecan mesecni trosak: " (format "%.2f" (double (average-expense expenses))))
     (str "Poslednji servis: " type " " km " km")
     (str "Troskovi servisa: " (total-service-cost services))]))

(defn service-line [{:keys [id type km date cost parts]}]
  (format "%2d  %-15s %7d km  %s  %5s  %s"
          id (name type) km date (or cost "-") (str/join ", " parts)))

(defn services-lines [{:keys [services]}]
  (conj (mapv service-line services)
        (str "Malih: " (count (types-services services :small))
             " | ostalih: " (count (filter (complement small-service?) services)))))

(defn expense-years [expenses]
  (sort (distinct (map #(subs (:month %) 0 4) expenses))))

(defn expenses-lines [{:keys [expenses]}]
  (vec (concat
         (for [year (expense-years expenses)]
           (str year ": " (total-expenses (year-expenses expenses year))))
         ["Top 3:"]
         (for [{:keys [month amount]} (top-expenses expenses 3)]
           (str "  " month " " amount)))))

(defn next-service-lines [db]
  (let [nexts   (take 3 (next-small (:services db) :small small-service-interval))
        current (current-km (all-kms db))]
    [(str "Na km: " (str/join ", " nexts))
     (str "Preostalo do prvog: " (- (first nexts) current) " km")]))


(defn check-expense-input [expenses month amount-str]
  (let [amount (parse-long amount-str)]
    (cond
      (not (re-matches #"\d{6}" month))     {:error "format mora biti YYYYMM"}
      (some #(= month (:month %)) expenses) {:error (str "trosak za " month " vec postoji")}
      (nil? amount)                         {:error "mora biti ceo broj"}
      (neg? amount)                         {:error "ne sme biti negativna vrednost"}
      :else                                 {:month month :amount amount})))

(defn add-expense-input [db month amount-str]
  (let [result (check-expense-input (:expenses db) month amount-str)]
    (if-let [error (:error result)]
      {:db db :message (str "greska: " error)}
      (let [db2 (add-expense db (:month result) (:amount result))]
        {:db      db2
         :message (str "trosak dodat. ukupno: " (total-expenses (:expenses db2)))}))))

(def menu-lines
  ["" "1) Pregled" "2) Servisi" "3) Troskovi" "4) Dodaj trosak"
   "5) Sledeci mali servis" "0) Izlaz"])

(def reports
  {"1" summary-lines
   "2" services-lines
   "3" expenses-lines
   "5" next-service-lines})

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

(defn -main [& args]
  (run-menu! (load-db "app-data")))