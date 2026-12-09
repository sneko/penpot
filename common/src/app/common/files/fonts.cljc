;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns app.common.files.fonts
  "Custom fonts belong to a team, and each team gives them its own ids. These
  helpers find and replace the ids of fonts that a team does not have."
  (:require
   [app.common.data :as d]
   [app.common.files.helpers :as cfh]
   [app.common.types.text :as txt]
   [cuerdas.core :as str]))

(def ^:private custom-prefix "custom-")

(defn missing-font?
  "Whether `node`, a text node or a typography, uses a custom font that is
  not in `font-ids`, the ids of the fonts of the team."
  [font-ids {:keys [font-id font-family]}]
  (and (string? font-id)
       (not (str/blank? font-family))
       (or (str/blank? font-id)
           (and (str/starts-with? font-id custom-prefix)
                (not (contains? font-ids font-id))))))

(defn- update-object-fonts
  [update-font shape]
  (cond-> shape
    (and (cfh/text-shape? shape) (some? (:content shape)))
    (update :content #(txt/transform-nodes update-font %))))

(defn- update-container-fonts
  [container update-font]
  (d/update-when container :objects d/update-vals (partial update-object-fonts update-font)))

(defn relink-fonts
  "Make the texts and typographies of `data` (a file data) that use a missing
  custom font use the font of the team with the same family. `fonts` maps the
  id of each font of the team to its family."
  [data fonts]
  (let [font-ids    (set (keys fonts))
        ;; Sorted to always choose the same font when two share their family
        families    (reduce (fn [result [id family]]
                              (cond-> result
                                (not (contains? result family))
                                (assoc family id)))
                            {}
                            (sort-by key fonts))
        update-font (fn [node]
                      (let [font-id (when (missing-font? font-ids node)
                                      (get families (:font-family node)))]
                        (cond-> node
                          (some? font-id)
                          (assoc :font-id font-id))))]
    (if (empty? fonts)
      data
      (-> data
          (d/update-when :pages-index d/update-vals #(update-container-fonts % update-font))
          (d/update-when :components d/update-vals #(update-container-fonts % update-font))
          (d/update-when :typographies d/update-vals update-font)))))

(def ^:private font-attrs
  [:font-id :font-family :font-variant-id :font-weight :font-style])

(defn get-custom-fonts
  "The custom fonts that `object`, a shape or a typography, uses: one map of
  `font-attrs` per variant."
  [object]
  (let [nodes (if (cfh/text-shape? object)
                (some->> (:content object) (txt/node-seq))
                [object])]
    (into #{}
          (comp (filter #(and (string? (:font-id %))
                              (str/starts-with? (:font-id %) custom-prefix)
                              (not (str/blank? (:font-family %)))))
                (map #(-> (select-keys % font-attrs)
                          ;; older files may keep it as a number
                          (d/update-when :font-weight str))))
          nodes)))

(defn get-missing-fonts
  "The custom fonts of `data` (a file data) that the team does not have and
  that `relink-fonts` cannot relink, as maps of `font-attrs`. `fonts` maps
  the id of each font of the team to its family."
  [data fonts]
  (let [font-ids (set (keys fonts))
        families (set (vals fonts))
        objects  (for [container (concat (vals (:pages-index data))
                                         (vals (:components data)))
                       object    (vals (:objects container))]
                   object)]
    (into #{}
          (comp (mapcat get-custom-fonts)
                (remove #(or (contains? font-ids (:font-id %))
                             (contains? families (:font-family %)))))
          (concat objects (vals (:typographies data))))))

(defn replace-fonts
  "Make the texts and typographies of `data` (a file data) use the fonts the
  user chose in place of missing ones. Each of `replacements` names the
  missing font in `:from-font-id` and `:from-font-variant-id`, and the font
  to use in `font-attrs`."
  [data replacements]
  (let [index       (reduce (fn [index {:keys [from-font-id from-font-variant-id] :as replacement}]
                              (let [target (select-keys replacement font-attrs)]
                                (-> index
                                    (assoc [from-font-id from-font-variant-id] target)
                                    ;; for a variant nobody chose, any of the same font
                                    (update [from-font-id nil] #(or % target)))))
                            {}
                            replacements)
        update-font (fn [{:keys [font-id font-variant-id] :as node}]
                      (if-let [target (or (get index [font-id font-variant-id])
                                          (get index [font-id nil]))]
                        (merge node target)
                        node))]
    (if (empty? replacements)
      data
      (-> data
          (d/update-when :pages-index d/update-vals #(update-container-fonts % update-font))
          (d/update-when :components d/update-vals #(update-container-fonts % update-font))
          (d/update-when :typographies d/update-vals update-font)))))
