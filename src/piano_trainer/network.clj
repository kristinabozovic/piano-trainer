(ns piano-trainer.network
  (:import (ai.onnxruntime OrtEnvironment OrtSession$SessionOptions OnnxTensor)))

(def classes ["stable" "speeding-up" "slowing-down" "uneven"])
(def model-file "rhythm_model.onnx")
(def n-chunks 8)
(def min-notes 17)

(defn gaps-from-times [times]
  (->> (map - (rest times) times)
       (filter pos?)
       (map double)))

(defn median [numbers]
  (let [sorted (vec (sort numbers))
        n (count sorted)
        middle (quot n 2)]
    (if (odd? n)
      (nth sorted middle)
      (/ (+ (nth sorted (dec middle)) (nth sorted middle)) 2.0))))

(defn normalize-gaps [gaps]
  (let [m (median gaps)]
    (map #(/ % m) gaps)))

(defn clip [x]
  (min 3.0 (max 0.0 x)))

(defn chunk-sizes [n]
  (let [base (quot n n-chunks)
        extra (rem n n-chunks)]
    (map #(if (< % extra) (inc base) base) (range n-chunks))))

(defn split-into-chunks [values]
  (loop [remaining values
         sizes (chunk-sizes (count values))
         chunks []]
    (if (empty? sizes)
      chunks
      (recur (drop (first sizes) remaining)
             (rest sizes)
             (conj chunks (take (first sizes) remaining))))))

(defn mean [values]
  (/ (reduce + values) (count values)))

(defn spread [values]
  (let [m (mean values)]
    (Math/sqrt (mean (map #(* (- % m) (- % m)) values)))))

(defn session-features [played]
  (let [gaps (map clip (normalize-gaps (gaps-from-times played)))
        chunks (split-into-chunks gaps)]
    (vec (concat (map mean chunks) (map spread chunks)))))


