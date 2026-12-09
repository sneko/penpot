;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns app.main.data.workspace.fix-deleted-fonts
  "The texts of a file can use custom fonts its team does not have. This
  happens when:

  - Exporting/importing files to different teams or penpot instances
  - Moving files from one team to another in the same instance
  - Custom fonts are explicitly deleted in the team area

  When the file opens, those fonts are relinked to the fonts of the team with
  the same family. For the others, the user adds them to the team, chooses a
  font to use instead, or keeps them missing."
  (:require
   [app.common.files.fonts :as cff]
   [app.common.files.helpers :as cfh]
   [app.main.data.changes :as dch]
   [app.main.data.helpers :as dsh]
   [app.main.data.modal :as modal]
   [app.main.fonts :as fonts]
   [app.util.storage :as storage]
   [beicon.v2.core :as rx]
   [potok.v2.core :as ptk]))

(defn- team-fonts
  "The id of each font the team can use, to its family."
  []
  (update-vals @fonts/fontsdb :family))

(defn- text-shapes
  [container]
  (-> (select-keys container [:id])
      (assoc :objects (into {}
                            (filter (comp cfh/text-shape? val))
                            (:objects container)))))

(defn- fonts-data
  "The parts of `data` (a file data) that use fonts."
  [data]
  {:pages-index (update-vals (:pages-index data) text-shapes)
   :components (update-vals (:components data) text-shapes)
   :typographies (:typographies data)})

(defn- container-changes
  [container-key old new]
  (for [[id shape] (:objects new)
        :when (not= (:content shape) (get-in old [:objects id :content]))]
    {:type :mod-obj
     :id id
     container-key (:id new)
     ;; the same font for the main and its copies: not an override
     :operations [{:type :set :attr :content :val (:content shape) :ignore-touched true}
                  {:type :set :attr :position-data :val nil :ignore-touched true}]}))

(defn- data-changes
  [old new]
  (vec (concat
        (mapcat (fn [[id page]]
                  (container-changes :page-id (get-in old [:pages-index id]) page))
                (:pages-index new))
        (mapcat (fn [[id component]]
                  (container-changes :component-id (get-in old [:components id]) component))
                (:components new))
        (for [[id typography] (:typographies new)
              :when (not= typography (get-in old [:typographies id]))]
          {:type :mod-typography :typography typography}))))

(defn- commit-fonts
  [origin changes]
  (dch/commit-changes
   {:origin origin
    :redo-changes changes
    :undo-changes []
    :save-undo? false}))

(defn- dismissed-fonts
  "The ids of the missing fonts of the file that the user chose to keep."
  [file-id]
  (get-in @storage/user [::dismissed (str file-id)] #{}))

(defn dismiss-fonts!
  [file-id font-ids]
  (swap! storage/user update-in [::dismissed (str file-id)] (fnil into #{}) font-ids))

(defn check-missing-fonts
  "Relink the missing fonts of the file by family, then ask the user about
  the others, unless they chose to keep them."
  [file-id]
  (ptk/reify ::check-missing-fonts
    ptk/WatchEvent
    (watch [it state _]
      (when (get-in state [:permissions :can-edit])
        (let [fonts     (team-fonts)
              data      (fonts-data (dsh/lookup-file-data state file-id))
              relinked  (cff/relink-fonts data fonts)
              changes   (data-changes data relinked)
              dismissed (dismissed-fonts file-id)
              missing   (->> (cff/get-missing-fonts relinked fonts)
                             (remove #(contains? dismissed (:font-id %)))
                             (not-empty))]
          (rx/concat
           (if (seq changes)
             (rx/of (commit-fonts it changes))
             (rx/empty))
           (if missing
             (rx/of (modal/show :missing-fonts {:fonts (vec missing) :file file-id}))
             (rx/empty))))))))

(defn fix-missing-fonts
  "Apply the `replacements` the user chose for the missing fonts of the
  file, and relink those the user added to the team."
  [file-id replacements]
  (ptk/reify ::fix-missing-fonts
    ptk/WatchEvent
    (watch [it state _]
      (let [data    (fonts-data (dsh/lookup-file-data state file-id))
            fixed   (-> data
                        (cff/replace-fonts replacements)
                        (cff/relink-fonts (team-fonts)))
            changes (data-changes data fixed)]
        (if (seq changes)
          (rx/of (commit-fonts it changes))
          (rx/empty))))))
