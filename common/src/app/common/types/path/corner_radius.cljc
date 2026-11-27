;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns app.common.types.path.corner-radius
  (:require
   [app.common.data :as d]
   [app.common.geom.point :as gpt]
   [app.common.math :as mth]
   [app.common.types.path.helpers :as helpers]
   [app.common.types.path.impl :as impl]))

(defn- get-subpaths
  [content]
  (reduce (fn [result [_ segment :as entry]]
            (if (or (empty? result)
                    (= :move-to (:command segment))
                    (= :close-path (:command (second (peek (peek result))))))
              (conj result [entry])
              (update result (dec (count result)) conj entry)))
          []
          (d/enumerate content)))

(defn- get-vertices
  [subpath]
  (let [explicit-close? (= :close-path (-> subpath peek second :command))
        entries         (if explicit-close? (pop subpath) subpath)
        first-node      (some-> entries first second helpers/segment->point)
        last-command    (-> entries peek second)
        repeat-close?   (and (> (count entries) 2)
                             (= :line-to (:command last-command))
                             (= first-node (helpers/segment->point last-command)))]
    {:vertices (if repeat-close? (pop entries) entries)
     :closed (or explicit-close? repeat-close?)
     :repeated (when repeat-close? (peek entries))
     :close-command (when explicit-close? (second (peek subpath)))}))

(defn- get-corner
  [{:keys [vertices closed repeated]} index]
  (let [size (count vertices)]
    (when (and (>= size 3)
               (or closed (< 0 index (dec size))))
      (let [[node-index segment] (nth vertices index)
            [_ previous]         (nth vertices (mod (dec index) size))
            [_ following]        (nth vertices (mod (inc index) size))
            incoming-line?       (or (zero? index)
                                     (= :line-to (:command segment)))
            outgoing-line?       (or (= :line-to (:command following))
                                     (and closed (= index (dec size))))]
        (when (and incoming-line? outgoing-line?)
          (let [point    (helpers/segment->point segment)
                before   (gpt/subtract (helpers/segment->point previous) point)
                after    (gpt/subtract (helpers/segment->point following) point)
                before-l (gpt/length before)
                after-l  (gpt/length after)]
            (when (and (pos? before-l) (pos? after-l))
              (let [in  (gpt/scale before (/ 1.0 before-l))
                    out (gpt/scale after (/ 1.0 after-l))
                    dot (gpt/dot in out)]
                (when (< -0.999999 dot 0.999999)
                  {:index node-index
                   :alias (when (zero? index) (first repeated))
                   :point point
                   :incoming in
                   :outgoing out
                   :limit (/ (min before-l after-l) 2.0)
                   :angle (mth/acos dot)})))))))))

(defn- get-corners
  [content]
  (mapcat (fn [subpath]
            (let [path (get-vertices subpath)]
              (keep (partial get-corner path) (range (count (:vertices path))))))
          (get-subpaths content)))

(defn- get-corner-indices
  [{:keys [index alias]}]
  (cond-> [index] (some? alias) (conj alias)))

(defn get-eligible-indices
  "Returns the editable line-to-line corners, including either command at a closed seam."
  [content]
  (into #{} (mapcat get-corner-indices) (get-corners content)))

(defn set-radius
  "Sets the requested radius on the selected vertices, without moving their points."
  [content indices radius]
  (if (and (seq indices) (mth/finite? radius) (<= 0 radius))
    (let [updates (into #{}
                        (mapcat (fn [corner]
                                  (let [node-indices (get-corner-indices corner)]
                                    (when (some indices node-indices)
                                      node-indices))))
                        (get-corners content))]
      (if (seq updates)
        (impl/from-plain
         (reduce (fn [segments index]
                   (if (zero? radius)
                     (update-in segments [index :params] dissoc :radius)
                     (assoc-in segments [index :params :radius] radius)))
                 (vec content)
                 updates))
        content))
    content))

(defn- get-arc
  [{:keys [point incoming outgoing limit angle]} radius]
  (let [half-angle   (/ angle 2.0)
        tan-half     (mth/tan half-angle)
        distance     (min limit (/ radius tan-half))
        radius       (* distance tan-half)
        handle       (* (/ 4.0 3.0) (mth/tan (/ (- mth/PI angle) 4.0)) radius)
        start        (gpt/add point (gpt/scale incoming distance))
        end          (gpt/add point (gpt/scale outgoing distance))
        start-handle (gpt/subtract start (gpt/scale incoming handle))
        end-handle   (gpt/subtract end (gpt/scale outgoing handle))]
    [start end (helpers/make-curve-to end start-handle end-handle)]))

(defn- round-subpath
  [subpath]
  (let [{:keys [vertices repeated close-command] :as path} (get-vertices subpath)
        arcs (into {}
                   (keep-indexed
                    (fn [i [_ segment]]
                      (let [radius (or (get-in segment [:params :radius])
                                       (when (zero? i) (get-in (second repeated) [:params :radius])))]
                        (when (and (some? radius) (pos? radius))
                          (when-let [corner (get-corner path i)]
                            [i (get-arc corner radius)])))))
                   vertices)]
    (if (empty? arcs)
      (mapv second subpath)
      (let [[first-start first-end first-curve] (get arcs 0)
            start (if first-end (helpers/make-move-to first-end) (second (first vertices)))
            body  (reduce (fn [result i]
                            (if-let [[from _ curve] (get arcs i)]
                              (conj result (helpers/make-line-to from) curve)
                              (conj result (second (nth vertices i)))))
                          [start]
                          (range 1 (count vertices)))]
        (cond-> body
          first-curve (conj (helpers/make-line-to first-start) first-curve)
          (and repeated (nil? first-curve)) (conj (second repeated))
          close-command (conj close-command))))))

(defn rendered-content
  "Materializes the curves for display while the original path keeps its editable vertices."
  [content]
  (when (some? content)
    (impl/with-cache content ::rendered-content
      (if (impl/has-corner-radii? content)
        (impl/from-plain (into [] (mapcat round-subpath) (get-subpaths content)))
        content))))
