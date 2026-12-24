(ns piano-trainer.core
  (:require [clojure.string :as str]
            [clojure.java.io :as io]
            [piano-trainer.network :as network])
  (:import (javax.sound.sampled AudioSystem TargetDataLine AudioFormat DataLine$Info)
           (javax.sound.midi MidiSystem ShortMessage)
           (java.net.http HttpClient HttpRequest HttpRequest$BodyPublishers HttpResponse HttpResponse$BodyHandlers)
           (java.net URI)))



;; Deviation for each note (abs error)
(defn calculate-deviations
  [expected played]
  (map (fn [e p] (abs (- e p)))
       expected
       played))

(defn compute-average-deviation [expected played]
  (let [diffs (calculate-deviations expected played)]
    (if (seq diffs)
      (/ (reduce + diffs) (* 1.0 (count diffs)))
      0.0)))

;;Evaluates the rhythm based on a given tolerance
(defn evaluate-rhythm
  [expected played tolerance]
  (let [average (compute-average-deviation expected played)]
    (if (<= average tolerance)
      (str "Rhythm is accurate. Average deviation: " average " ms")
      (str "Rhythm is inaccurate. Average deviation: " average " ms"))))

(defn normalize-rhythm [rhythm-vector]
  (if (empty? rhythm-vector)
    []
    (let [first-time (first rhythm-vector)]
      (mapv #(- % first-time) rhythm-vector))))             ;;first strike always begins at 0


(defn rhythm-gaps [rhythm]
  (map - (rest rhythm) rhythm))

(defn median [numbers]
  (let [sorted (vec (sort numbers))]
    (nth sorted (quot (count sorted) 2))))

(defn typical-interval [rhythm]
  (if (< (count rhythm) 2)
    500
    (median (rhythm-gaps rhythm))))

(defn generate-metronome-rhythm [bpm beats-per-mesure total-measuures]
  (let [interval-ms (/ 60000.0 bpm)
        total-beats (* beats-per-mesure total-measuures)]
    ;;retrun array ms for every beats grouped by measure
    (mapv #(int (* % interval-ms)) (range total-beats))))

;;for each expected beat looking for the nearest played note
(defn distance [a b]
  (abs (- a b)))

(defn closest-played [beat played]
  (apply min-key #(distance % beat) played))

(defn match-beats [expected played]
  (mapv #(closest-played % played) expected))

;;expected beats until the moment when playing is stopped
(defn beats-until [expected last-time]
  (vec (filter #(<= % last-time)  expected)))

(defn expected-to-compare [norm-expected norm-played]
  (let [last-time (+ (last norm-played) (/ (typical-interval norm-expected) 2))]
    (beats-until norm-expected last-time)))

(defn load-midi-sequence [filepath]
  (MidiSystem/getSequence (io/file filepath)))

;;extracts all midi events from one track as seq
(defn track-events [track]
  (map #(.get track %) (range (.size track))))

;; is event real note's stroke
(defn note-on-event? [event]
  (let [msg (.getMessage event)]
    (and (instance? ShortMessage msg)
         (= ShortMessage/NOTE_ON (.getCommand ^ShortMessage msg))
         (pos? (.getData2 ^ShortMessage msg)))))

(defn tick-ms [tick resolution tempo]
  (long (/ (* tick tempo) (* resolution 1000))))

(defn parse-midi-to-rhythm
  ([filepath] (parse-midi-to-rhythm filepath 120))
  ([filepath bpm]
   (try
     (let [sequence (load-midi-sequence filepath)
           resolution (.getResolution sequence)
           tempo (long (/ 60000000 bpm))]
       (->> (.getTracks sequence)
            (mapcat track-events)
            (filter note-on-event?)
            (map #(.getTick %))
            (map #(tick-ms % resolution tempo))
            distinct
            sort
            vec
            normalize-rhythm))
     (catch Exception e
       (println "ERROR during reading file: " (.getMessage e))
       []))))

(defn discover-midi-songs [dir-path]
  (let [dir (io/file dir-path)]
    (if (.exists dir)
      (->> (file-seq dir)
           (filter #(and (.isFile %) (.endsWith (.getName %) ".mid")))
           (reduce (fn [acc file]
                     (let [filename (.getName file)
                           composer (.getName (.getParentFile file))
                           song-key (keyword (clojure.string/replace filename #"\.mid$" ""))]
                       (assoc acc song-key {:title       filename
                                            :composer    composer
                                            :path        (.getAbsolutePath file)
                                            :default-bpm 120})))
                   {}))
      (do (println "Folder doesn't exist") {}))))


(defn midi-song-rhythm
  ([songs song-key]
   (midi-song-rhythm songs song-key (:default-bpm (get songs song-key) 120)))
  ([songs song-key bpm]
   (let [song (get songs song-key)]
     (if-let [path (:path song)]
       (parse-midi-to-rhythm path bpm)
       (do
         (println "Song not found:" song-key)
         [])))))


(defn start-listening []
  (let [format (AudioFormat. 48000.0 16 1 true false)
        info (DataLine$Info. TargetDataLine format)
        ^TargetDataLine line (AudioSystem/getLine info)]
    (.open line format)
    (.start line)
    (println "I'm listening the microfone so play something on the piano!")
    line))

(defn bytes-to-max-amplitude
  "Evaluating max amplitude from the bytes array (16 bit)"
  [buffer bytes-read]
  (loop [i 0 max-val 0]
    (if (>= i bytes-read)
      max-val
      (let [b1 (aget buffer i)
            b2 (aget buffer (+ i 1))
            sample (bit-or (bit-shift-left (bit-and b2 255) 8)
                           (bit-and b1 255))
            signed-sample (if (> sample 32767) (- sample 65536) sample)
            abs-val (abs (long signed-sample))]
        (recur (+ i 2) (max max-val abs-val))))))

(def session-start-time (atom nil))
(def recorded-rhythm (atom []))


(defn print-levels [seconds]
  (let [line (start-listening)
        buffer (byte-array 1024)
        end (+ (System/currentTimeMillis) (* 1000 seconds))]
    (while (< (System/currentTimeMillis) end)
      (let [bytes-read (.read line buffer 0 1024)]
        (println (bytes-to-max-amplitude buffer bytes-read))))
    (.close line)))


(def noise-threshold 200)
(def jump-ratio 1.3)
(def history-size 4)

(defn add-to-history [history amplitude]
  (vec (take-last history-size (conj history amplitude))))

(defn loud-enough? [amplitude]
  (> amplitude noise-threshold))

(defn sudden-jump? [amplitude history]
  (> amplitude (* jump-ratio (max (apply min history) 1))))

(defn cooldown-passed? [now last-hit cooldown-ms]
  (> (- now last-hit) cooldown-ms))

(defn note-onset? [amplitude history now last-hit cooldown-ms]
  (and (loud-enough? amplitude)
       (sudden-jump? amplitude history)
       (cooldown-passed? now last-hit cooldown-ms)))

;;cooldown mustn't be longer than space between notes
(defn cooldown-for-interval [interval-ms]
  (min 250 (* 0.7 interval-ms)))

(defn past-warmup? [relative-time]
  (> relative-time 2000))                                   ;;ignore first 2sec

(defn record-hit! [relative-time amplitude]
  (swap! recorded-rhythm conj relative-time)
  (println "Note detected. Time: " relative-time "ms, Amplitude: " amplitude))



(defn read-audio-stream [^TargetDataLine line cooldown-ms]
  (let [buffer-size 1024
        buffer (byte-array buffer-size)
        last-hit-time (atom 0)
        amplitude-history (atom [0])]

    (reset! session-start-time (System/currentTimeMillis))
    (reset! recorded-rhythm [])

    (println "Audio stream reading started, so you can play something...")
    (future
      (try
        (while (.isOpen line)
          (let [bytes-read (.read line buffer 0 buffer-size)]
            (when (> bytes-read 0)
              ;;computing sound's strength from 16bit sample
              (let [max-amplitude (bytes-to-max-amplitude buffer bytes-read)
                    history @amplitude-history
                    current-time (System/currentTimeMillis)]
                (swap! amplitude-history add-to-history max-amplitude)
                (when (note-onset? max-amplitude history current-time @last-hit-time cooldown-ms)
                  ;;noting time of impact relative to the start
                  (let [relative-time (- current-time @session-start-time)]
                    (when (past-warmup? relative-time)
                      (reset! last-hit-time current-time)
                      (record-hit! relative-time max-amplitude))))))))
        (catch Exception e
          (println "ERROR:" (.getMessage e))
          (.printStackTrace e))))))


(defn save-session-to-filee [expected played matched filename label]
  (let [session-data {:timestamp (System/currentTimeMillis)
                      :label label
                      :expected expected
                      :played played
                      :matched matched
                      :deviations (calculate-deviations expected matched)}]
    ;;write to a file in EDN format and move to a new line
    (spit filename (str (pr-str session-data) "\n") :append true)
    (println "Session is successfully saved to a file: " filename)))




(defn escape-json-str [s]
  (-> (str s)
      (str/replace "\\" "\\\\")
      (str/replace "\"" "\\\"")
      (str/replace "\n" "\\n")
      (str/replace "\r" "")))

(defn build-agent-prompt [expected played deviation]
  (str "I'm a student who's practising rhythm on piano. "
       "Expected rhythm (ms): " (vec expected) ". "
       "Played rhythm (ms): " (vec played) ". "
       "Average deviation: " (format "%.1f" (double deviation)) " ms. "
       "Reply in at most 3 short sentences, where deviations were and give me advice for practising."))

(defn build-chat-request-body [model-name prompt]
  (str "{\"model\":\"" (escape-json-str model-name) "\","
       "\"messages\":[{\"role\":\"user\",\"content\":\"" (escape-json-str prompt) "\"}],"
       "\"max_tokens\":140,"
       "\"temperature\":0.5}"))

(defn extract-assistent-content [response-body]
  (let [s (str response-body)
        marker "\"content\": \""
        start-idx (.indexOf s marker)]
    (if (neg? start-idx)
      s
      (let [val-start (+ start-idx (count marker))
            val-end (.indexOf s "\"" val-start)]
        (if (neg? val-end)
          s
          (-> (subs s val-start val-end)
              (str/replace "\\n" "\n")
              (str/replace "\\\"" "\"")
              (str/replace "\\\\" "\\")))))))


(defn post-chat-completion [api-url json-body]
  (let [client (.build (HttpClient/newBuilder))
        request (-> (HttpRequest/newBuilder)
                    (.uri (URI/create api-url))
                    (.header "Content-Type" "application/json")
                    (.POST (HttpRequest$BodyPublishers/ofString json-body))
                    (.build))
        response (.send client request (HttpResponse$BodyHandlers/ofString))]
    {:status (.statusCode response)
     :body   (.body response)}))

(defn ask-ai-agent
  ([expected played deviation]
   (ask-ai-agent expected played deviation "http://localhost:1235/v1/chat/completions" "google/gemma-4-e2b"))
  ([expected played deviation api-url model-name]
   (try
     (let [prompt (build-agent-prompt expected played deviation)
           body (build-chat-request-body model-name prompt)
           {:keys [status body]} (post-chat-completion api-url body)]
       (if (<= 200 status 299)
         (extract-assistent-content body)
         (str "API HTTP ERROR (" status "): " body)))
     (catch Exception e
       (str "ERROR during loading with local ai server: " e)))))
;;(ask-ai-agent [0 500 1000 1500]
;              [0 530 970 1580]
;              32.5
;              "http://localhost:1235/v1/chat/completions"
;              "google/gemma-4-e2b")


(def intro-notes 32)

(defn intro-interval [rhythm]
  (typical-interval (take intro-notes rhythm)))

(defn start-metronome-practise [bpm beats-per-measure total-measures]
  (let [expected (generate-metronome-rhythm bpm beats-per-measure total-measures)
        cooldown (cooldown-for-interval (intro-interval expected))
        line (start-listening)
        stream (read-audio-stream line cooldown)]
    {:bpm      bpm
     :expected expected
     :line     line
     :stream   stream}))


(defn start-midi-practise [songs song-key bpm]
  (let [expected (midi-song-rhythm songs song-key bpm)
        cooldown (cooldown-for-interval (intro-interval expected))
        line (start-listening)
        stream (read-audio-stream line cooldown)]
    {:song-key song-key
     :bpm      bpm
     :expected expected
     :line     line
     :stream   stream}))


;;predict for tempo played by user,
;; factor-how much is my space between notes longer than expected
(defn tempo-factor [norm-expected norm-played]
  (if (< (count norm-played) 2)
    1.0
    (/ (typical-interval norm-played) (double (typical-interval (take (count norm-played) norm-expected))))))

(defn scale-to-player [expected factor]
  (mapv #(Math/round (double (* % factor))) expected))

(defn tempo-percent [factor]
  (Math/round (double (* 100 (- (/ 1.0 factor) 1)))))

(defn tempo-report [factor]
  (let [percent (tempo-percent factor)]
    (cond
      (> percent 3) (str "Tempo: you played " percent "% faster than the chosen tempo.")
      (< percent -3) (str "Tempo: you played " (- percent) "% slower than the chosen tempo.")
      :else "Tempo: you kept the chosen tempo.")))

;;if tempo is >2x faster/slower
(defn plausible-tempo? [factor]
  (< 0.5 factor 2.0))

(defn tempo-warning [factor]
  (when-not (plausible-tempo? factor)
    "WARNING: Tempo is too different from the chosen one."))

(defn stop-and-evaluate
  ([line expected tolerance filename]
   (stop-and-evaluate line expected tolerance filename nil))
  ([line expected tolerance filename label]
   (.close line)
   (if (empty? @recorded-rhythm)
     (println "No notes were detected.")
     (let [norm-played (normalize-rhythm @recorded-rhythm)
           factor (tempo-factor (normalize-rhythm expected) norm-played)
           scaled-expected (scale-to-player (normalize-rhythm expected) factor)
           norm-expected (expected-to-compare scaled-expected norm-played)
           matched (match-beats norm-expected norm-played)
           result (evaluate-rhythm norm-expected matched tolerance)
           avg-dev (compute-average-deviation norm-expected matched)]
       (println "RESULT OF PRACTISING:")
       (println (tempo-report factor))
       (when-let [warning (tempo-warning factor)]
         (println warning))
       (println result)
       (println "Rhythm pattern:" (network/classify norm-played))
       (save-session-to-filee norm-expected norm-played matched filename label)
       (println "\nAI AGENT:")
       (println (ask-ai-agent norm-expected matched avg-dev))
       result))))

(defn load-dataset [filename]
  (try
    (with-open [rdr (io/reader filename)]
      (->> (line-seq rdr)                                   ;;reading line by line, transforming string into map
           (remove clojure.string/blank?)
           (map read-string)
           vec))
    (catch java.io.FileNotFoundException e
      (println "File is not found: " (.getMessage e))
      [])
    (catch Exception e
      (println "ERROR during reading file: " (.getMessage e))
      [])))



;;Metronome practise
;;(def session (start-metronome-practise 60 4 3))
;;(stop-and-evaluate (:line session) (:expected session) 250 "dataset.edn")


;;MIDI practise
;;(def songs (discover-midi-songs "midi"))
;;(def session (start-midi-practise songs :bach_846 60))
;;(stop-and-evaluate (:line session) (:expected session) 150 "dataset.edn" :stable)

;;(def session (start-midi-practise songs :mz_545_1 120))
;(stop-and-evaluate (:line session) (:expected session) 150 "experiments.edn" :stable)