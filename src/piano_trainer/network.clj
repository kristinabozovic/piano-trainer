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