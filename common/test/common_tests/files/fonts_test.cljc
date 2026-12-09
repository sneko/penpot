;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns common-tests.files.fonts-test
  (:require
   [app.common.files.fonts :as cff]
   [clojure.test :as t]))

(def ^:private team-fonts
  {"custom-team" "Marianne"})

(defn- text-content
  [font-id font-family]
  {:type "root"
   :children [{:type "paragraph-set"
               :children [{:type "paragraph"
                           :font-id font-id
                           :font-family font-family
                           :children [{:text "hello"
                                       :font-id font-id
                                       :font-family font-family}]}]}]})

(defn- file-data
  [font-id font-family]
  {:pages-index {:page1 {:objects {:text1 {:type :text
                                           :content (text-content font-id font-family)}
                                   :rect1 {:type :rect}}}}
   :components {:deleted1 {:objects {:text2 {:type :text
                                             :content (text-content font-id font-family)}}}
                :component1 {:name "no objects"}}
   :typographies {:typography1 {:font-id font-id :font-family font-family}}})

(t/deftest relinks-missing-fonts-by-family
  (t/is (= (file-data "custom-team" "Marianne")
           (cff/relink-fonts (file-data "custom-other" "Marianne") team-fonts))))

(t/deftest relinks-texts-without-font-id
  (t/is (= (file-data "custom-team" "Marianne")
           (cff/relink-fonts (file-data "" "Marianne") team-fonts))))

(t/deftest keeps-fonts-of-the-team
  (let [fonts (assoc team-fonts "custom-a" "Marianne")
        data  (file-data "custom-team" "Marianne")]
    (t/is (= data (cff/relink-fonts data fonts)))))

(t/deftest keeps-fonts-of-other-providers
  (let [data (file-data "gfont-marianne" "Marianne")]
    (t/is (= data (cff/relink-fonts data team-fonts)))))

(t/deftest keeps-missing-fonts-of-an-unknown-family
  (let [data (file-data "custom-other" "Spectral")]
    (t/is (= data (cff/relink-fonts data team-fonts)))))

(t/deftest keeps-everything-when-the-team-has-no-font
  (let [data (file-data "custom-other" "Marianne")]
    (t/is (= data (cff/relink-fonts data {})))))

(t/deftest chooses-the-same-font-when-several-share-the-family
  (t/is (= (file-data "custom-a" "Marianne")
           (cff/relink-fonts (file-data "custom-other" "Marianne")
                             {"custom-b" "Marianne" "custom-a" "Marianne"}))))

(t/deftest lists-the-custom-fonts-of-a-text
  (t/is (= #{{:font-id "custom-other" :font-family "Marianne"}}
           (cff/get-custom-fonts {:type :text :content (text-content "custom-other" "Marianne")}))))

(t/deftest lists-the-custom-font-of-a-typography
  (t/is (= #{{:font-id "custom-other" :font-family "Marianne"}}
           (cff/get-custom-fonts {:font-id "custom-other" :font-family "Marianne" :name "Title"}))))

(t/deftest lists-no-font-of-other-providers
  (t/is (= #{} (cff/get-custom-fonts {:type :text :content (text-content "gfont-roboto" "Roboto")}))))

(def ^:private replacement
  {:from-font-id "custom-other"
   :from-font-variant-id nil
   :font-id "gfont-roboto"
   :font-family "Roboto"
   :font-variant-id "regular"
   :font-weight "400"
   :font-style "normal"})

(defn- with-variant
  [data]
  (let [attrs {:font-variant-id "regular" :font-weight "400" :font-style "normal"}
        node  #(merge % attrs)]
    (-> data
        (update-in [:pages-index :page1 :objects :text1 :content :children 0 :children 0] node)
        (update-in [:pages-index :page1 :objects :text1 :content :children 0 :children 0 :children 0] node)
        (update-in [:components :deleted1 :objects :text2 :content :children 0 :children 0] node)
        (update-in [:components :deleted1 :objects :text2 :content :children 0 :children 0 :children 0] node)
        (update-in [:typographies :typography1] node))))

(t/deftest replaces-missing-fonts-by-the-chosen-ones
  (t/is (= (with-variant (file-data "gfont-roboto" "Roboto"))
           (cff/replace-fonts (file-data "custom-other" "Marianne") [replacement]))))

(t/deftest replaces-each-variant-by-its-own-choice
  (let [bold (assoc replacement
                    :from-font-variant-id "normal-700"
                    :font-variant-id "700"
                    :font-weight "700")
        data (-> (file-data "custom-other" "Marianne")
                 (assoc-in [:typographies :typography1 :font-variant-id] "normal-700"))]
    (t/is (= "700"
             (get-in (cff/replace-fonts data [replacement bold])
                     [:typographies :typography1 :font-variant-id])))))

(t/deftest keeps-the-fonts-not-replaced
  (let [data (file-data "custom-another" "Spectral")]
    (t/is (= data (cff/replace-fonts data [replacement])))))
