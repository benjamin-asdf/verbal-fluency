(ns cascade.lang
  "Language registry + wordlist loading + dictionary/prefix lookups.

   Words are stored in *normalized* form. For German that means
   ä→ae, ö→oe, ü→ue, ß→ss. User input is normalized before lookup,
   so 'glück' and 'glueck' both match, while 'gluck' (bare-letter
   shortcut) is still rejected."
  (:require [reagent.core :as r]
            [clojure.string :as str]))

(def languages
  {:en {:id :en :label "English" :file "/words_en.txt" :flag "EN"
        :char-class "a-z"}
   :de {:id :de :label "Deutsch" :file "/words_de.txt" :flag "DE"
        :char-class "a-zäöüß"}})

(defonce !state
  (r/atom {:active :en
           :dicts {}     ;; {lang-id -> #{normalized-words}}
           :prefixes {}  ;; {lang-id -> {normalized-prefix -> [words]}}
           :loading #{}}))

(def min-words-per-prefix 30)

(defn- normalize-de [^String s]
  (-> s
      (str/replace "ä" "ae")
      (str/replace "ö" "oe")
      (str/replace "ü" "ue")
      (str/replace "ß" "ss")))

(defn normalize
  ([s] (normalize s (:active @!state)))
  ([s lang]
   (let [s (str/lower-case (or s ""))]
     (case lang
       :de (normalize-de s)
       s))))

(defn- index-by-prefix [words n]
  (->> words
       (group-by #(when (>= (count %) n) (subs % 0 n)))
       (filter (fn [[k ws]] (and (some? k) (>= (count ws) min-words-per-prefix))))
       (into {})))

(defn- token-pattern [lang]
  (re-pattern (str "[" (:char-class (get languages lang)) "]{3,}")))

(defn loaded? [lang] (some? (get-in @!state [:dicts lang])))
(defn loading? [lang] (contains? (:loading @!state) lang))

(defn load!
  "Fetch and index wordlist for given language. Returns JS promise."
  [lang]
  (if (loaded? lang)
    (js/Promise.resolve true)
    (let [{:keys [file]} (get languages lang)
          pattern (token-pattern lang)]
      (swap! !state update :loading conj lang)
      (-> (js/fetch file)
          (.then #(.text %))
          (.then (fn [text]
                   (let [ws (->> (str/split-lines text)
                                 (map str/trim)
                                 (filter #(re-matches pattern %))
                                 (map #(normalize % lang))
                                 set)]
                     (swap! !state #(-> %
                                        (assoc-in [:dicts lang] ws)
                                        (assoc-in [:prefixes lang] (index-by-prefix ws 2))
                                        (update :loading disj lang)))
                     (count ws))))
          (.catch (fn [err]
                    (swap! !state update :loading disj lang)
                    (js/console.error "Wordlist load failed for" (name lang) err)
                    (throw err)))))))

(defn set-active! [lang] (swap! !state assoc :active lang))
(defn active [] (:active @!state))

(defn dict [lang] (get-in @!state [:dicts lang]))
(defn prefixes [lang] (get-in @!state [:prefixes lang]))

(defn valid?
  ([word] (valid? word (active)))
  ([word lang]
   (contains? (dict lang) (normalize word lang))))

(defn random-prefix
  ([] (random-prefix (active)))
  ([lang]
   (when-let [ps (prefixes lang)]
     (when (seq ps)
       (rand-nth (vec (keys ps)))))))

(defn matches-prompt?
  ([prompt word] (matches-prompt? prompt word (active)))
  ([{:keys [type value]} word lang]
   (case type
     :starts-with (str/starts-with? (normalize word lang) value)
     false)))
