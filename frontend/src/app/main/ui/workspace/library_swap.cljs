;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns app.main.ui.workspace.library-swap
  (:require-macros [app.main.style :as stl])
  (:require
   [app.common.data :as d]
   [app.common.data.macros :as dm]
   [app.common.logic.library-swap :as clsw]
   [app.common.types.components-list :as ctkl]
   [app.common.types.file :as ctf]
   [app.common.uuid :as uuid]
   [app.main.data.modal :as modal]
   [app.main.data.notifications :as ntf]
   [app.main.data.workspace.libraries :as dwl]
   [app.main.refs :as refs]
   [app.main.render :refer [component-svg]]
   [app.main.store :as st]
   [app.main.ui.components.search-bar :refer [search-bar*]]
   [app.main.ui.ds.buttons.button :refer [button*]]
   [app.main.ui.ds.buttons.icon-button :refer [icon-button*]]
   [app.main.ui.ds.controls.checkbox :refer [checkbox*]]
   [app.main.ui.ds.controls.select :refer [select*]]
   [app.main.ui.ds.foundations.assets.icon :as i :refer [icon*]]
   [app.main.ui.ds.foundations.typography :as t]
   [app.main.ui.ds.foundations.typography.heading :refer [heading*]]
   [app.main.ui.ds.foundations.typography.text :refer [text*]]
   [app.main.ui.workspace.sidebar.assets.common :as cmm]
   [app.util.dom :as dom]
   [app.util.i18n :refer [c tr]]
   [clojure.set :as set]
   [cuerdas.core :as str]
   [rumext.v2 :as mf]))

(mf/defc dialog*
  {::mf/private true}
  [{:keys [title file-id accept-label accept-disabled on-accept children]}]
  (let [on-close
        (mf/use-fn
         (mf/deps file-id)
         #(modal/show! :libraries-dialog {:file-id file-id}))]

    [:div {:class (stl/css :modal-overlay) :data-testid "library-swap-modal"}
     [:div {:class (stl/css :modal-dialog)}
      [:> icon-button* {:class (stl/css :close-btn)
                        :on-click on-close
                        :aria-label (tr "labels.close")
                        :variant "ghost"
                        :icon i/close}]
      [:> heading* {:level 2 :typography "headline-medium" :class (stl/css :modal-title)}
       title]
      [:div {:class (stl/css :modal-content)} children]
      [:div {:class (stl/css :modal-footer)}
       (if (some? on-accept)
         [:*
          [:> button* {:variant "secondary" :type "button" :on-click on-close}
           (tr "labels.cancel")]
          [:> button* {:variant "primary"
                       :type "button"
                       :disabled accept-disabled
                       :on-click on-accept}
           accept-label]]
         [:> button* {:variant "primary" :type "button" :on-click on-close}
          (tr "labels.close")])]]]))

(defn- use-selection
  "The set of ids of the ticked matches, and the handler to change it."
  [initial]
  (let [selected* (mf/use-state initial)
        on-toggle (mf/use-fn
                   (fn [event]
                     (let [id (-> (dom/get-current-target event)
                                  (dom/get-data "id")
                                  (uuid/parse))]
                       (swap! selected* d/toggle-selection id true))))]
    (mf/with-effect [initial]
      (reset! selected* initial))
    [(deref selected*) on-toggle selected*]))

(defn- use-libraries
  [file-id]
  (let [files (mf/deref refs/files)]
    (mf/with-memo [files file-id]
      (refs/select-libraries files file-id))))

;; --- Replacement of a library

(def ^:private search-threshold
  "From this number of components, a search field helps to find one."
  8)

(mf/defc component-preview*
  "The thumbnail of the component `component-id` of `library`. When it cannot be
  drawn, the copy `sample` of `file`, if any, is drawn instead."
  {::mf/private true}
  [{:keys [library component-id file sample]}]
  (let [data      (:data library)
        component (when (some? component-id) (ctkl/get-component data component-id))
        root      (when (some? component) (ctf/get-component-root data component))
        container (when (some? component) (ctf/get-component-page data component))
        objects   (when (some? sample)
                    (get-in file [:data :pages-index (:page-id sample) :objects]))
        copy      (get objects (:id sample))]
    [:div {:class (stl/css :preview)}
     (cond
       (and (some? root) (some? container))
       [:> cmm/component-item-thumbnail* {:file-id (:id library)
                                          :class (stl/css :preview-image)
                                          :root-shape root
                                          :component component
                                          :container container}]

       (some? copy)
       [:& component-svg {:root-shape copy
                          :objects objects
                          :class (stl/css :preview-image)}])]))

(mf/defc replacement-row*
  {::mf/private true}
  [{:keys [item file source libraries checked on-toggle]}]
  (let [{:keys [component-id name copies replacement sample]} item
        id (dm/str "replace-" component-id)]
    [:li {:class (stl/css :table-row) :data-testid "replacement"}
     [:div {:class (stl/css :component)}
      [:> checkbox* {:id id
                     :data-id (dm/str component-id)
                     :checked checked
                     :disabled (nil? replacement)
                     :on-change on-toggle}]
      [:label {:for id :class (stl/css :component-label)}
       [:> component-preview* {:library source
                               :component-id component-id
                               :file file
                               :sample sample}]
       [:> text* {:as "span" :typography t/body-small :class (stl/css :component-name)}
        name]]]
     [:> text* {:as "span" :typography t/body-small :class (stl/css :copies)}
      (dm/str copies)]
     (if (some? replacement)
       [:div {:class (stl/css :component-label)}
        [:> component-preview* {:library (get libraries (:library-id replacement))
                                :component-id (:component-id replacement)}]
        [:div {:class (stl/css :component-text)}
         [:> text* {:as "span" :typography t/body-small :class (stl/css :component-name)}
          (:name replacement)]
         (when-not (clsw/safe-replacement? item)
           [:> text* {:as "span" :typography t/body-small :class (stl/css :to-review)}
            (tr "workspace.libraries.swap.to-review")])]]
       [:> text* {:as "span" :typography t/body-small :class (stl/css :not-found)}
        (tr "workspace.libraries.swap.not-found")])]))

(mf/defc replacement-table*
  "The components of the old library used in the file, each with the one that
  replaces it, to tick those to replace."
  {::mf/private true}
  [{:keys [matches file source target libraries selected on-toggle on-toggle-all]}]
  (let [selectable (filter :replacement matches)
        all?       (and (seq selectable)
                        (every? #(contains? selected (:id %)) selectable))]
    [:ul {:class (stl/css :table)}
     [:li {:class (stl/css :table-header)}
      [:div {:class (stl/css :component)}
       [:> checkbox* {:id "replace-all"
                      :checked (boolean all?)
                      :disabled (empty? selectable)
                      :aria-label (tr "workspace.libraries.swap.select-all")
                      :on-change on-toggle-all}]
       [:label {:for "replace-all" :class (stl/css :header-label)}
        (or (:name source) (tr "workspace.libraries.swap.missing-library"))]]
      [:span {:class (stl/css :copies)}
       (tr "workspace.libraries.swap.copies-header")]
      [:span {:class (stl/css :header-label)} (:name target)]]
     (for [{:keys [id] :as item} matches]
       [:> replacement-row* {:key (dm/str id)
                             :item item
                             :file file
                             :source source
                             :libraries libraries
                             :checked (contains? selected id)
                             :on-toggle on-toggle}])]))

(mf/defc replace-library-dialog
  {::mf/register modal/components
   ::mf/register-as :replace-library}
  [{:keys [file-id library-id]}]
  (let [linked-libraries (use-libraries file-id)
        shared-libraries (mf/deref refs/shared-files)
        file             (get linked-libraries file-id)

        options
        (mf/with-memo [linked-libraries shared-libraries]
          (->> (merge shared-libraries linked-libraries)
               (vals)
               (remove #(contains? #{file-id library-id} (:id %)))
               (map (fn [{:keys [id name]}] {:id (dm/str id) :label name}))
               (sort-by (comp str/lower :label))
               (into [{:id "none" :label (tr "workspace.libraries.swap.choose-library")}])))

        target-id*       (mf/use-state nil)
        target-id        (deref target-id*)
        linked?          (some? (get-in linked-libraries [target-id :data]))

        ;; A library not linked yet is only loaded, to look at its components:
        ;; it is linked when the replacement is done
        preview*         (mf/use-state nil)
        preview          (let [preview (deref preview*)]
                           (when (and (not linked?) (= target-id (:id preview)))
                             preview))

        libraries
        (mf/with-memo [linked-libraries preview]
          (cond-> linked-libraries
            (some? preview) (assoc (:id preview) preview)))

        source           (get libraries library-id)
        target           (or (get libraries target-id)
                             (get shared-libraries target-id))
        loaded?          (some? (get-in libraries [target-id :data]))

        search*          (mf/use-state "")
        search           (deref search*)

        items
        (mf/with-memo [file libraries library-id target-id loaded?]
          (when ^boolean loaded?
            (dwl/get-library-replacements file libraries library-id target-id)))

        ;; The components only used inside other copies follow them
        matches
        (mf/with-memo [items]
          (->> items
               (filter #(pos? (:copies %)))
               (sort-by (fn [item]
                          (cond
                            (nil? (:replacement item))     2
                            (clsw/safe-replacement? item)  0
                            :else                          1)))
               (map #(assoc % :id (:component-id %)))
               (vec)))

        visible
        (mf/with-memo [matches search]
          (if (str/blank? search)
            matches
            (filterv #(str/includes? (str/lower (:name %)) (str/lower (str/trim search)))
                     matches)))

        initial
        (mf/with-memo [matches]
          (into #{} (comp (filter clsw/safe-replacement?) (map :id)) matches))

        [selected on-toggle selected*]
        (use-selection initial)

        copies
        (->> matches
             (filter #(contains? selected (:id %)))
             (map :copies)
             (reduce + 0))

        on-change
        (mf/use-fn #(reset! target-id* (uuid/parse* %)))

        on-search
        (mf/use-fn #(reset! search* %))

        on-toggle-all
        (mf/use-fn
         (mf/deps visible)
         (fn [event]
           (let [ids (into #{} (comp (filter :replacement) (map :id)) visible)]
             (if (dom/checked? (dom/get-target event))
               (swap! selected* set/union ids)
               (swap! selected* set/difference ids)))))

        on-accept
        (mf/use-fn
         (mf/deps file-id library-id target-id items selected preview)
         (fn []
           (let [replacements (into {}
                                    (comp (filter :replacement)
                                          (filter #(or (zero? (:copies %))
                                                       (contains? selected (:component-id %))))
                                          (map (juxt :component-id :replacement)))
                                    items)]
             (st/emit! (dwl/replace-library file-id library-id target-id replacements :library preview)
                       (ntf/success (tr "workspace.libraries.swap.done" (c (count selected)))))
             (modal/show! :libraries-dialog {:file-id file-id}))))]

    (mf/with-effect [target-id linked?]
      (when (and (some? target-id) (not linked?))
        (st/emit! (dwl/load-library-preview target-id #(reset! preview* %)))))

    [:> dialog* {:title (tr "workspace.libraries.swap.title")
                 :file-id file-id
                 :accept-label (tr "workspace.libraries.swap.replace")
                 :accept-disabled (or (not loaded?) (empty? selected))
                 :on-accept on-accept}
     [:> text* {:as "p" :typography t/body-medium}
      (tr "workspace.libraries.swap.description")]

     [:> select* {:options options
                  :has-portal true
                  :default-selected (if (some? target-id) (dm/str target-id) "none")
                  :on-change on-change}]

     (cond
       (nil? target-id)
       nil

       (not loaded?)
       [:> text* {:as "p" :typography t/body-small}
        (tr "workspace.libraries.loading")]

       :else
       [:*
        [:> text* {:as "p" :typography t/body-small}
         (tr "workspace.libraries.swap.found"
             (count (filter :replacement matches))
             (count matches))
         " · "
         (tr "workspace.libraries.swap.to-replace" (c copies))]
        (when (> (count matches) search-threshold)
          [:> search-bar* {:on-change on-search
                           :value search
                           :placeholder (tr "workspace.libraries.swap.search")
                           :icon-id i/search}])
        [:> replacement-table* {:matches visible
                                :file file
                                :source source
                                :target target
                                :libraries libraries
                                :selected selected
                                :on-toggle on-toggle
                                :on-toggle-all on-toggle-all}]])]))

(defn use-missing-libraries
  "The libraries used in the file that are not available."
  [file-id]
  (let [libraries (use-libraries file-id)
        file      (get libraries file-id)]
    (mf/with-memo [file libraries]
      (clsw/get-missing-libraries file (dissoc libraries file-id)))))

(mf/defc missing-libraries*
  "The libraries used in the file that are not available, as
  `use-missing-libraries` gives them, to replace them."
  [{:keys [file-id missing]}]
  (let [shared-libraries (mf/deref refs/shared-files)

        on-reconnect
        (mf/use-fn
         (mf/deps file-id)
         (fn [event]
           (let [library-id (-> (dom/get-current-target event)
                                (dom/get-data "library-id")
                                (uuid/parse))]
             (st/emit! (dwl/link-file-to-library file-id library-id)))))

        on-replace
        (mf/use-fn
         (mf/deps file-id)
         (fn [event]
           (let [library-id (-> (dom/get-current-target event)
                                (dom/get-data "library-id")
                                (uuid/parse))]
             (modal/show! :replace-library {:file-id file-id :library-id library-id}))))

        on-show
        (mf/use-fn
         (mf/deps missing)
         (fn [event]
           (let [library-id (-> (dom/get-current-target event)
                                (dom/get-data "library-id")
                                (uuid/parse))
                 shapes     (:shapes (d/seek #(= library-id (:id %)) missing))]
             (st/emit! (modal/hide)
                       (dwl/select-copies shapes)))))]

    (for [{:keys [id name copies]} missing
          ;; Still there but not linked anymore: it can be linked back
          :let [shared (get shared-libraries id)]]
      [:div {:class (stl/css :missing-library)
             :key (dm/str id)
             :data-testid "missing-library"}
       [:div
        [:> text* {:as "div" :typography t/body-medium :class (stl/css :missing-name)}
         (cond
           (some? name)   (tr "workspace.libraries.swap.missing-components" name)
           (some? shared) (tr "workspace.libraries.swap.not-linked" (:name shared))
           :else          (tr "workspace.libraries.swap.missing-library"))]
        [:> text* {:as "div" :typography t/body-small}
         (tr "workspace.libraries.swap.copies" (c copies))]]
       [:div {:class (stl/css :missing-actions)}
        [:> button* {:variant "ghost"
                     :type "button"
                     :data-library-id (dm/str id)
                     :on-click on-show}
         (tr "workspace.libraries.swap.show")]
        [:> button* {:variant "secondary"
                     :type "button"
                     :data-library-id (dm/str id)
                     :on-click on-replace}
         (tr "workspace.libraries.swap.replace")]
        (when (and (nil? name) (some? shared))
          [:> button* {:variant "primary"
                       :type "button"
                       :data-library-id (dm/str id)
                       :on-click on-reconnect}
           (tr "workspace.libraries.swap.reconnect")])]])))

;; --- Detached copies

(mf/defc attach-row*
  {::mf/private true}
  [{:keys [item file libraries checked on-toggle]}]
  (let [{:keys [id name page-id detail replacement]} item
        input-id (dm/str "attach-" id)]
    [:li {:class (stl/css :table-row) :data-testid "detached"}
     [:div {:class (stl/css :component)}
      [:> checkbox* {:id input-id
                     :data-id (dm/str id)
                     :checked checked
                     :disabled (nil? replacement)
                     :on-change on-toggle}]
      [:label {:for input-id :class (stl/css :component-label)}
       [:> component-preview* {:file file :sample {:page-id page-id :id id}}]
       [:div {:class (stl/css :component-text)}
        [:> text* {:as "span" :typography t/body-small :class (stl/css :component-name)}
         name]
        [:> text* {:as "span" :typography t/body-small :class (stl/css :component-detail)}
         detail]]]]
     [:> icon* {:icon-id i/arrow-right :size "s" :class (stl/css :arrow)}]
     (if (some? replacement)
       (let [library (get libraries (:library-id replacement))]
         [:div {:class (stl/css :component-label)}
          [:> component-preview* {:library library
                                  :component-id (:component-id replacement)}]
          [:div {:class (stl/css :component-text)}
           [:> text* {:as "span" :typography t/body-small :class (stl/css :component-name)}
            (:name replacement)]
           [:> text* {:as "span" :typography t/body-small :class (stl/css :component-detail)}
            (:name library)]]])
       [:> text* {:as "span" :typography t/body-small :class (stl/css :not-found)}
        (tr "workspace.libraries.swap.not-found")])]))

(mf/defc attach-table*
  "The boards that look like detached copies, each with the component to make
  it a copy of again, to tick those to attach."
  {::mf/private true}
  [{:keys [matches file libraries selected on-toggle on-toggle-all]}]
  (let [selectable (filter :replacement matches)
        all?       (and (seq selectable)
                        (every? #(contains? selected (:id %)) selectable))]
    [:ul {:class (stl/css :table)}
     [:li {:class (stl/css :table-header)}
      [:div {:class (stl/css :component)}
       [:> checkbox* {:id "attach-all"
                      :checked (boolean all?)
                      :disabled (empty? selectable)
                      :aria-label (tr "workspace.libraries.swap.select-all")
                      :on-change on-toggle-all}]
       [:label {:for "attach-all" :class (stl/css :header-label)}
        (tr "workspace.libraries.attach.detached-header")]]
      [:span]
      [:span {:class (stl/css :header-label)}
       (tr "workspace.libraries.attach.component-header")]]
     (for [{:keys [id] :as item} matches]
       [:> attach-row* {:key (dm/str id)
                        :item item
                        :file file
                        :libraries libraries
                        :checked (contains? selected id)
                        :on-toggle on-toggle}])]))

(mf/defc attach-copies-dialog
  {::mf/register modal/components
   ::mf/register-as :attach-copies}
  [{:keys [file-id]}]
  (let [libraries (use-libraries file-id)
        file      (get libraries file-id)

        matches
        (mf/with-memo [file libraries]
          (->> (dwl/get-detached-copies file libraries)
               (mapv (fn [{:keys [shape-id page-id] :as item}]
                       (assoc item
                              :id shape-id
                              :detail (get-in file [:data :pages-index page-id :name]))))))

        initial   (mf/with-memo [] #{})

        [selected on-toggle selected*]
        (use-selection initial)

        on-toggle-all
        (mf/use-fn
         (mf/deps matches)
         (fn [event]
           (let [ids (into #{} (comp (filter :replacement) (map :id)) matches)]
             (if (dom/checked? (dom/get-target event))
               (swap! selected* set/union ids)
               (swap! selected* set/difference ids)))))

        on-accept
        (mf/use-fn
         (mf/deps file-id matches selected)
         (fn []
           (st/emit! (dwl/attach-copies file-id (filterv #(contains? selected (:id %)) matches))
                     (ntf/success (tr "workspace.libraries.attach.done" (c (count selected)))))
           (modal/show! :libraries-dialog {:file-id file-id})))]

    [:> dialog* {:title (tr "workspace.libraries.attach.title")
                 :file-id file-id
                 :accept-label (tr "workspace.libraries.attach.accept")
                 :accept-disabled (empty? selected)
                 :on-accept (when (seq matches) on-accept)}
     (if (empty? matches)
       [:> text* {:as "p" :typography t/body-medium}
        (tr "workspace.libraries.attach.empty")]
       [:*
        [:> text* {:as "p" :typography t/body-medium}
         (tr "workspace.libraries.attach.description")]
        [:> attach-table* {:matches matches
                           :file file
                           :libraries libraries
                           :selected selected
                           :on-toggle on-toggle
                           :on-toggle-all on-toggle-all}]])]))
