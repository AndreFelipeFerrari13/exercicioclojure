(ns atividades.clojure)

(def conceito-limites
  {:A 90
   :B 80
   :C 70
   :D 60})

(defn classificar-nota [nota]
  (cond
    (>= nota (:A conceito-limites)) "A"
    (>= nota (:B conceito-limites)) "B"
    (>= nota (:C conceito-limites)) "C"
    (>= nota (:D conceito-limites)) "D"
    :else "F"))

(defn desempenho-geral [media]
  (if (>= media 80)
    "Turma excelente!"
    (if (>= media 60)
      "Bom desempenho!"
      "Necessario melhorar!")))

(defn exibir-resultados [notas aprovados]
  (let [quantidade (count notas)
        media (/ (reduce + notas) quantidade)
        media-double (double media)]
    (println (format "\nMedia da turma: %.1f" media-double))
    (println "Aprovados:" aprovados)
    (println "Desempenho geral:" (desempenho-geral media-double))))

(defn ler-int [prompt]
  (print prompt)
  (flush)
  (Integer/parseInt (read-line)))

(defn ler-string [prompt]
  (print prompt)
  (flush)
  (read-line))

(defn -main []
  (let [quantidade (ler-int "Quantos alunos na turma? ")
        notas (atom [])
        aprovados (atom 0)]
    (dotimes [i quantidade]
      (let [nome (ler-string (format "\nNome do aluno %d: " (inc i)))
            nota (loop []
                   (let [n (ler-int "Nota: ")]
                     (if (and (>= n 0) (<= n 100))
                       n
                       (do
                         (println "Nota invalida! Digite um valor entre 0 e 100.")
                         (recur)))))
            conceito (classificar-nota nota)]
        (println (format "%s - Conceito: %s" nome conceito))
        (swap! notas conj nota)
        (when (>= nota 60)
          (swap! aprovados inc))))
    (exibir-resultados @notas @aprovados)))


