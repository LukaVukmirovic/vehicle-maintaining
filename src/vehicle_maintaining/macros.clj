(ns vehicle-maintaining.macros)

(defmacro if-valid
  [[result-name check-expr] error-name then else]
  `(let [checked# ~check-expr]
     (if-let [~error-name (:error checked#)]
       ~else
       (let [~result-name checked#]
         ~then))))
