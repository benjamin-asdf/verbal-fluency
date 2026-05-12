(ns cascade.core
  (:require [reagent.core :as r]
            [reagent.dom.client :as rdc]
            [cascade.lang :as lang]
            [cascade.modes :as modes]))

(defonce !app
  (r/atom {:phase :menu
           :selected-mode :cascade
           :game-state nil}))

(defonce !root (atom nil))
(defonce !raf-id (atom nil))

(defn- now-ms [] (js/performance.now))

(defn- active-mode [] (modes/by-id (:selected-mode @!app)))

(defn- tick! []
  (let [m (active-mode)
        tick-fn (:tick m)]
    (when tick-fn
      (swap! !app update :game-state tick-fn (now-ms))))
  (reset! !raf-id (js/requestAnimationFrame tick!)))

(defn- start-loop! []
  (when @!raf-id (js/cancelAnimationFrame @!raf-id))
  (reset! !raf-id (js/requestAnimationFrame tick!)))

(defn- stop-loop! []
  (when @!raf-id (js/cancelAnimationFrame @!raf-id))
  (reset! !raf-id nil))

(defn- start-game! []
  (let [m (active-mode)]
    (when (modes/ready? m)
      (-> (lang/load! (lang/active))
          (.then (fn [_]
                   (swap! !app assoc
                          :phase :playing
                          :game-state ((:init m) (now-ms) {}))
                   (start-loop!)))))))

(defn- back-to-menu! []
  (stop-loop!)
  (swap! !app assoc :phase :menu :game-state nil))

(defn- on-submit []
  (let [m (active-mode)]
    (swap! !app update :game-state (:submit m))))

(defn- on-input [e]
  (swap! !app assoc-in [:game-state :input] (.. e -target -value)))

(defn- on-key [e]
  (when (= "Enter" (.-key e))
    (.preventDefault e)
    (on-submit)))

(defn- pick-language! [lang]
  (lang/set-active! lang)
  (lang/load! lang))

;; --- views ---

(defn mode-card [{:keys [id name description status]} selected? on-click]
  [:div.mode-card
   {:class (str (when selected? "selected ")
                (when (= :coming-soon status) "disabled"))
    :on-click (when (not= :coming-soon status) on-click)}
   [:div.mode-header
    [:h3 name]
    (when (= :coming-soon status)
      [:span.tag "soon"])]
   [:p description]])

(defn language-picker []
  (let [active (lang/active)]
    [:div.lang-row
     [:span.lang-label "language"]
     (for [[id {:keys [label flag]}] lang/languages]
       ^{:key id}
       [:button.lang-btn
        {:class (when (= id active) "active")
         :on-click #(pick-language! id)}
        [:span.lang-flag flag] " " label
        (when (lang/loading? id) [:span.lang-status " …"])])]))

(defn menu-view []
  (let [{:keys [selected-mode]} @!app
        sel (active-mode)
        lang-supported? (contains? (:languages sel) (lang/active))]
    [:div.menu
     [:h1 "Verbal Fluency"]
     [:p.subtitle "Keyboard word games for vocabulary speed."]
     [:div.mode-list
      (for [m modes/registry]
        ^{:key (:id m)}
        [mode-card m
         (= (:id m) selected-mode)
         #(swap! !app assoc :selected-mode (:id m))])]
     [language-picker]
     (when-not lang-supported?
       [:p.warn "This mode doesn't support " (name (lang/active)) " yet."])
     [:button.start
      {:on-click start-game!
       :disabled (or (not (modes/ready? sel))
                     (not lang-supported?))}
      "start"]]))

(defn play-view []
  (let [m (active-mode)
        state (:game-state @!app)]
    (cond
      (= :ended (:phase state))
      [(:end-view m) state {:on-restart start-game! :on-menu back-to-menu!}]

      :else
      [(:play-view m) state {:on-input on-input :on-key on-key}])))

(defn app []
  (case (:phase @!app)
    :menu    [menu-view]
    :playing [play-view]
    [menu-view]))

(defn- mount! []
  (when-not @!root
    (reset! !root (rdc/create-root (.getElementById js/document "app"))))
  (rdc/render @!root [app]))

(defn reload! []
  (mount!))

(defn main []
  (mount!)
  ;; preload default language in the background
  (lang/load! :en))
