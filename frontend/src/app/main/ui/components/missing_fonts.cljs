;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns app.main.ui.components.missing-fonts
  "The table of the fonts that files use and their team does not have: for
  each one, the user adds its files to the team, chooses a font to use
  instead, or keeps it missing."
  (:require-macros [app.main.style :as stl])
  (:require
   [app.common.data :as d]
   [app.common.logging :as log]
   [app.common.media :as cm]
   [app.main.data.fonts :as df]
   [app.main.data.notifications :as ntf]
   [app.main.fonts :as fonts]
   [app.main.repo :as rp]
   [app.main.store :as st]
   [app.main.ui.ds.buttons.icon-button :refer [icon-button*]]
   [app.main.ui.ds.controls.combobox :refer [combobox*]]
   [app.main.ui.ds.foundations.assets.icon :as i :refer [icon*]]
   [app.main.ui.ds.foundations.typography :as t]
   [app.main.ui.ds.foundations.typography.text :refer [text*]]
   [app.util.dom :as dom]
   [app.util.i18n :refer [tr]]
   [beicon.v2.core :as rx]
   [cuerdas.core :as str]
   [okulary.core :as l]
   [rumext.v2 :as mf]))

(def ^:private ref:team-fonts
  (l/derived :fonts st/state))

(def ^:private font-file-types
  ".ttf,.otf,.woff,.woff2,font/ttf,font/otf,font/woff,font/woff2")

(defn- add-team-font
  "Upload the font files the user chose for a missing font to the team, under
  the family of the missing font, so the texts that use it relink to it by
  family. Ends once the font database knows the new font, so it is also
  offered for the other missing fonts."
  [blobs team-id font-family installed-fonts]
  (->> (df/process-upload blobs team-id)
       (rx/map (fn [fonts]
                 (df/merge-and-group-fonts {} installed-fonts
                                           (update-vals fonts #(assoc % :font-family font-family)))))
       (rx/mapcat (fn [fonts]
                    (when (empty? fonts)
                      (throw (ex-info "No font to upload" {:font-family font-family})))
                    (rx/from (vals fonts))))
       (rx/mapcat df/upload-font-variant)
       (rx/last)
       (rx/mapcat (fn [_] (rp/cmd! :get-font-variants {:team-id team-id})))
       (rx/tap (fn [fonts] (st/emit! (df/fonts-fetched fonts))))))

(defn- variant-names
  "The variants of a missing font that the files use, like `Regular, Bold`."
  [fonts]
  (->> fonts
       (map (juxt #(d/parse-integer (:font-weight %) 400)
                  #(if (= "italic" (:font-style %)) 1 0)
                  #(cm/font-display-variant nil (:font-weight %) (:font-style %))))
       (distinct)
       (sort)
       (map last)
       (str/join ", ")))

(defn use-missing-fonts
  "The state of the table for `missing-fonts`, as the files use them: the
  fonts grouped by family, the choices and additions of the user, and
  `:replacements`, the replacements of the chosen fonts."
  [missing-fonts team-id]
  (let [missing    (mf/with-memo [missing-fonts]
                     (df/group-missing-fonts missing-fonts))
        all-fonts  (mf/deref fonts/fonts)
        team-fonts (mf/deref ref:team-fonts)

        ;; family of a missing font -> id of the font to use instead
        choices*   (mf/use-state {})
        choices    (deref choices*)
        ;; family of a missing font -> :adding or :added
        statuses*  (mf/use-state {})
        statuses   (deref statuses*)

        options
        (mf/with-memo [all-fonts]
          (into [{:id "" :label (tr "dashboard.import.missing-fonts.keep")}]
                (map (fn [{:keys [id name]}] {:id id :label name}))
                all-fonts))

        on-choose
        (mf/use-fn
         (fn [font-family id]
           (swap! choices* (fn [choices]
                             (if (some? (fonts/get-font-data id))
                               (assoc choices font-family id)
                               (dissoc choices font-family))))))

        on-add
        (mf/use-fn
         (mf/deps team-id team-fonts)
         (fn [font-family blobs]
           (swap! statuses* assoc font-family :adding)
           (->> (add-team-font blobs team-id font-family team-fonts)
                (rx/subs! (fn [_]
                            (swap! statuses* assoc font-family :added)
                            (swap! choices* dissoc font-family))
                          (fn [cause]
                            (swap! statuses* dissoc font-family)
                            (log/error :hint "cannot add a missing font" :cause cause)
                            (st/emit! (ntf/error (tr "errors.generic"))))))))]

    {:missing missing
     :options options
     :statuses statuses
     :on-choose on-choose
     :on-add on-add
     :adding? (some #(= :adding %) (vals statuses))
     :added? (some #(= :added %) (vals statuses))
     :replacements (->> (update-vals choices fonts/get-font-data)
                        (df/font-replacements missing))}))

(mf/defc missing-font-row*
  {::mf/private true}
  [{:keys [font-family variants options status on-choose on-add]}]
  (let [input-ref (mf/use-ref)

        on-click-add
        (mf/use-fn #(dom/click (mf/ref-val input-ref)))

        on-files
        (mf/use-fn
         (mf/deps font-family on-add)
         (fn [event]
           (let [target (dom/get-target event)
                 blobs  (some-> target (.-files) (array-seq))]
             (when (seq blobs)
               (on-add font-family blobs))
             ;; to choose the same files again
             (set! (.-value target) ""))))

        on-change
        (mf/use-fn
         (mf/deps font-family on-choose)
         (fn [id]
           (on-choose font-family id)))]

    [:tr {:class (stl/css :row)}
     [:td {:class (stl/css :name)}
      [:> text* {:as "span"
                 :typography t/body-medium
                 :class (stl/css :family)}
       font-family]
      [:> text* {:as "span"
                 :typography t/body-small
                 :class (stl/css :variants)}
       variants]]
     [:td {:class (stl/css :arrow)}
      [:> icon* {:icon-id i/row :size "m"}]]
     [:td {:class (stl/css :choice)}
      (if (= :added status)
        [:> text* {:as "span"
                   :typography t/body-small
                   :class (stl/css :added)}
         (tr "dashboard.import.missing-fonts.added")]
        [:> combobox* {:options options
                       :class (stl/css :select)
                       :placeholder (tr "dashboard.import.missing-fonts.choose")
                       :disabled (= :adding status)
                       :on-change on-change}])
      ;; still offered once added, for the variants that are missing
      [:> icon-button* {:variant "ghost"
                        :type "button"
                        :icon i/add
                        :aria-label (if (= :adding status)
                                      (tr "dashboard.import.missing-fonts.adding")
                                      (tr "dashboard.import.missing-fonts.add-hint"))
                        :disabled (= :adding status)
                        :on-click on-click-add}]
      [:input {:type "file"
               :ref input-ref
               :multiple true
               :accept font-file-types
               :class (stl/css :input)
               :on-change on-files}]]]))

(mf/defc missing-fonts-table*
  "The table for `state`, as `use-missing-fonts` answers it."
  [{:keys [state]}]
  (let [{:keys [missing options statuses on-choose on-add]} state]
    [:table {:class (stl/css :table)}
     [:thead
      [:tr {:class (stl/css :header)}
       [:th {:class (stl/css :header-cell)}
        (tr "dashboard.import.missing-fonts.font")]
       [:th {:class (stl/css :arrow)}]
       [:th {:class (stl/css :header-cell)}
        (tr "dashboard.import.missing-fonts.replace-with")]]]
     [:tbody {:class (stl/css :body)}
      (for [{:keys [font-family fonts]} missing]
        [:> missing-font-row* {:key font-family
                               :font-family font-family
                               :variants (variant-names fonts)
                               :options options
                               :status (get statuses font-family)
                               :on-choose on-choose
                               :on-add on-add}])]]))
