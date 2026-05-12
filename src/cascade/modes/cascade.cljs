(ns cascade.modes.cascade
  "Cascade: a prompt appears, type a matching word. No per-prompt timer —
   faster solves earn a larger speed bonus. 60-second round overall."
  (:require [cascade.lang :as lang]
            [clojure.string :as str]))

(def round-ms 60000)
(def speed-window-ms 5000)   ;; speed bonus tails off over this window
(def speed-bonus-max 150)    ;; max points from speed
(def length-points 10)       ;; per letter
(def streak-step 5)

(defn- new-prompt [now-ms]
  {:type :starts-with
   :value (lang/random-prefix)
   :spawned-at-ms now-ms})

(defn init [now-ms _opts]
  {:mode :cascade
   :phase :playing
   :started-at-ms now-ms
   :now-ms now-ms
   :input ""
   :used-words #{}
   :score 0
   :solved 0
   :skipped 0
   :streak 0
   :best-streak 0
   :flash nil
   :flash-until-ms 0
   :history []
   :current-prompt (new-prompt now-ms)})

(defn elapsed-ms [{:keys [started-at-ms now-ms]}]
  (- now-ms started-at-ms))

(defn time-left-ms [state]
  (max 0 (- round-ms (elapsed-ms state))))

(defn prompt-elapsed-ms [{:keys [current-prompt now-ms]}]
  (max 0 (- now-ms (:spawned-at-ms current-prompt))))

(defn speed-bonus-ratio
  "1.0 right at spawn, decays linearly to 0 after speed-window-ms."
  [state]
  (max 0.0 (- 1.0 (/ (prompt-elapsed-ms state) speed-window-ms))))

(defn current-speed-bonus [state]
  (int (* speed-bonus-max (speed-bonus-ratio state))))

(defn- score-word [word state streak]
  (+ (* length-points (count word))
     (current-speed-bonus state)
     (* streak streak-step)))

(defn- clear-flash [state]
  (if (and (:flash state) (>= (:now-ms state) (:flash-until-ms state)))
    (assoc state :flash nil)
    state))

(defn tick [{:keys [phase] :as state} now-ms]
  (if (not= phase :playing)
    state
    (let [state (-> state (assoc :now-ms now-ms) clear-flash)]
      (if (zero? (time-left-ms state))
        (assoc state :phase :ended)
        state))))

(defn skip [{:keys [now-ms current-prompt] :as state}]
  (if-not (= :playing (:phase state))
    state
    (-> state
        (update :skipped inc)
        (assoc :streak 0)
        (update :history conj {:prompt (:value current-prompt) :word nil :status :skipped})
        (assoc :input "" :current-prompt (new-prompt now-ms)))))

(defn submit [{:keys [input current-prompt used-words now-ms] :as state}]
  (if-not (= :playing (:phase state))
    state
    (let [word (-> input str/trim str/lower-case)
          normalized (lang/normalize word)]
      (cond
        (empty? word) state

        (contains? used-words normalized)
        (-> state
            (assoc :input "" :flash :duplicate :flash-until-ms (+ now-ms 400))
            (assoc :streak 0)
            (update :history conj {:prompt (:value current-prompt) :word word :status :rejected}))

        (not (lang/matches-prompt? current-prompt word))
        (-> state
            (assoc :input "" :flash :wrong :flash-until-ms (+ now-ms 400))
            (assoc :streak 0)
            (update :history conj {:prompt (:value current-prompt) :word word :status :rejected}))

        (not (lang/valid? word))
        (-> state
            (assoc :input "" :flash :unknown :flash-until-ms (+ now-ms 400))
            (assoc :streak 0)
            (update :history conj {:prompt (:value current-prompt) :word word :status :rejected}))

        :else
        (let [streak (inc (:streak state))
              pts (score-word word state streak)]
          (-> state
              (update :score + pts)
              (update :solved inc)
              (assoc :streak streak)
              (update :best-streak max streak)
              (update :used-words conj normalized)
              (update :history conj {:prompt (:value current-prompt)
                                     :word word
                                     :status :solved
                                     :points pts})
              (assoc :input "" :flash :solved :flash-until-ms (+ now-ms 600))
              (assoc :current-prompt (new-prompt now-ms))))))))

;; --- views ---

(defn hud [state]
  (let [tl-ms (time-left-ms state)
        tl (js/Math.ceil (/ tl-ms 1000))]
    [:div.hud
     [:div.stat [:div.label "score"]   [:div.value (:score state)]]
     [:div.stat [:div.label "streak"]  [:div.value (:streak state)]]
     [:div.stat [:div.label "solved"]  [:div.value (:solved state)]]
     [:div.stat [:div.label "skipped"] [:div.value (:skipped state)]]
     [:div.stat.time
      [:div.label "time"]
      [:div.value {:class (when (<= tl-ms 10000) "urgent")} tl]]]))

(defn prompt-stage [state]
  (let [ratio (speed-bonus-ratio state)
        bonus (current-speed-bonus state)]
    [:div.prompt-stage
     [:div.prompt-card
      [:div.prompt-type "starts with"]
      [:div.prompt-value (:value (:current-prompt state))]
      [:div.prompt-hint "type a word · press Enter · Esc to skip"]]
     [:div.bonus-row
      [:div.bonus-bar
       [:div.bonus-fill {:style {:width (str (* 100 ratio) "%")}}]]
      [:div.bonus-num (str "+" bonus)]]]))

(defn input-row [state {:keys [on-input on-key]}]
  [:div.input-row
   [:input {:type "text"
            :auto-focus true
            :auto-complete "off"
            :auto-capitalize "off"
            :spell-check "false"
            :value (:input state)
            :on-change on-input
            :on-key-down on-key
            :class (when (#{:wrong :unknown :duplicate} (:flash state)) "flash-bad")
            :placeholder "…"}]])

(defn history-strip [state]
  [:div.history
   (for [[i h] (map-indexed vector (take-last 8 (:history state)))]
     ^{:key i}
     [:span.hist-item {:class (name (:status h))}
      (case (:status h)
        :solved   (str "✓ " (:word h))
        :skipped  (str "» " (:prompt h) "…")
        :rejected (str "? " (:word h)))])])

(defn play-view [state handlers]
  [:div.game
   [hud state]
   [prompt-stage state]
   [input-row state handlers]
   [history-strip state]
   (when (= :solved (:flash state))
     (let [pts (:points (last (:history state)))]
       [:div.toast (str "+" pts)]))])

(defn end-view [state {:keys [on-restart on-menu]}]
  [:div.end
   [:h1 "round over"]
   [:div.final-stats
    [:div [:span.label "score"]   (:score state)]
    [:div [:span.label "solved"]  (:solved state)]
    [:div [:span.label "skipped"] (:skipped state)]
    [:div [:span.label "best streak"] (:best-streak state)]]
   [:button {:on-click on-restart} "play again"]
   [:button.ghost {:on-click on-menu} "menu"]])

;; --- mode-specific keys ---
(defn handle-key
  "Mode-level keybindings beyond Enter. Returns updated state or nil."
  [state key]
  (when (= "Escape" key)
    (skip state)))
