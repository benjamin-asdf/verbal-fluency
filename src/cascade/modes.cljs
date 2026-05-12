(ns cascade.modes
  "Registry of game modes. Each mode is a map with init/tick/submit + view fns."
  (:require [cascade.modes.cascade :as cascade]))

(def registry
  [{:id :cascade
    :name "Cascade"
    :description "A prompt appears. Type a matching word — the faster, the more points. 60s round."
    :languages #{:en :de}
    :init cascade/init
    :tick cascade/tick
    :submit cascade/submit
    :handle-key cascade/handle-key
    :play-view cascade/play-view
    :end-view cascade/end-view}

   ;; Placeholder entries — implementation pending.
   {:id :association
    :name "Association"
    :description "Type a word associated with the one shown. Speed = score."
    :languages #{:en}
    :status :coming-soon}

   {:id :chain
    :name "Chain"
    :description "Free-flowing word chain. Each word must associate with the last."
    :languages #{:en}
    :status :coming-soon}])

(defn by-id [id] (first (filter #(= id (:id %)) registry)))
(defn ready? [m] (and m (not= :coming-soon (:status m))))
