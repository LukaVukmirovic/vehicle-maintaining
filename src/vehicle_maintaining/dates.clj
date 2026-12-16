(ns vehicle-maintaining.dates
  (:import [java.time LocalDate YearMonth]
           [java.time.format DateTimeFormatter DateTimeParseException]
           [java.time.temporal ChronoUnit]))

(def yyyymmdd DateTimeFormatter/BASIC_ISO_DATE)
(def yyyymm (DateTimeFormatter/ofPattern "uuuuMM"))

(defn today []
  (LocalDate/now))

(defn parse-date [s]
  (LocalDate/parse s yyyymmdd))

(defn valid-date? [s]
  (try
    (parse-date s)
    true
    (catch DateTimeParseException _ false)))

(defn valid-month? [s]
  (try
    (YearMonth/parse s yyyymm)
    true
    (catch DateTimeParseException _ false)))

(defn plus-months [date n]
  (.plusMonths date n))

(defn days-between [from to]
  (.between ChronoUnit/DAYS from to))