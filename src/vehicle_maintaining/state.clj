(ns vehicle-maintaining.state)

(defn apply-input! [db-atom f & args]
  (let [[old new] (swap-vals! db-atom #(:db (apply f % args)))]
    {:changed? (not= old new)
     :message  (:message (apply f old args))}))