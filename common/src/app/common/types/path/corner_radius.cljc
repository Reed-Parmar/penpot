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

(defn- get-line-neighbors
  [{:keys [vertices closed]} index]
  (let [size (count vertices)]
    (when (and (>= size 3)
               (or closed (< 0 index (dec size))))
      (let [[_ segment]   (nth vertices index)
            [_ previous]  (nth vertices (mod (dec index) size))
            [_ following] (nth vertices (mod (inc index) size))]
        (when (and (or (zero? index) (= :line-to (:command segment)))
                   (or (= :line-to (:command following))
                       (and closed (= index (dec size)))))
          (mapv helpers/segment->point [previous segment following]))))))

(defn- get-corner
  [{:keys [vertices repeated] :as path} index]
  (when-let [[previous point following] (get-line-neighbors path index)]
    (let [before   (gpt/subtract previous point)
          after    (gpt/subtract following point)
          before-l (gpt/length before)
          after-l  (gpt/length after)]
      (when (and (pos? before-l) (pos? after-l))
        (let [in  (gpt/scale before (/ 1.0 before-l))
              out (gpt/scale after (/ 1.0 after-l))
              dot (gpt/dot in out)]
          (when (< -0.999999 dot 0.999999)
            {:index (first (nth vertices index))
             :alias (when (zero? index) (first repeated))
             :point point
             :incoming in
             :outgoing out
             :incoming-length before-l
             :outgoing-length after-l
             :angle (mth/acos dot)}))))))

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

(defn scale-radii
  [content factor]
  (if (and (not= factor 1) (impl/has-corner-radii? content))
    (impl/from-plain (mapv #(d/update-in-when % [:params :radius] * factor) content))
    content))

(defn- remove-straight-joints
  [{:keys [vertices repeated] :as path}]
  ;; A node inserted halfway along an edge does not shorten the edge for rounding.
  (let [remaining
        (into []
              (keep-indexed
               (fn [i entry]
                 (if-let [[previous point following] (get-line-neighbors path i)]
                   (let [before (gpt/subtract point previous)
                         after  (gpt/subtract following point)]
                     (when-not (and (pos? (gpt/dot before after))
                                    (mth/almost-zero? (gpt/point-line-distance point previous following)))
                       entry))
                   entry)))
              vertices)]
    (if (and (seq remaining)
             (not= (ffirst vertices) (ffirst remaining)))
      (let [[index segment] (first remaining)
            point           (helpers/segment->point segment)]
        (assoc path
               :vertices (assoc remaining 0 [index (assoc segment :command :move-to)])
               :repeated (when repeated [(first repeated) (helpers/make-line-to point)])))
      (assoc path :vertices remaining))))

(defn- get-arc
  [{:keys [point incoming outgoing angle]} distance]
  (let [radius       (* distance (mth/tan (/ angle 2.0)))
        handle       (* (/ 4.0 3.0) (mth/tan (/ (- mth/PI angle) 4.0)) radius)
        start        (gpt/add point (gpt/scale incoming distance))
        end          (gpt/add point (gpt/scale outgoing distance))
        start-handle (gpt/subtract start (gpt/scale incoming handle))
        end-handle   (gpt/subtract end (gpt/scale outgoing handle))]
    [start end (helpers/make-curve-to end start-handle end-handle)]))

(defn- get-edge-limit
  [length neighbor]
  (- length (min (/ length 2.0) (:distance neighbor 0))))

(defn- round-subpath
  [subpath]
  (let [{:keys [vertices repeated close-command] :as path}
        (remove-straight-joints (get-vertices subpath))

        corners
        (into {}
              (keep-indexed
               (fn [i [_ segment]]
                 (let [radius (or (get-in segment [:params :radius])
                                  (when (zero? i) (get-in (second repeated) [:params :radius])))]
                   (when (and (some? radius) (pos? radius))
                     (when-let [{:keys [angle incoming-length outgoing-length] :as corner} (get-corner path i)]
                       [i (assoc corner :distance (min incoming-length
                                                       outgoing-length
                                                       (/ radius (mth/tan (/ angle 2.0)))))])))))
              vertices)

        size (count vertices)
        arcs (into {}
                   (map (fn [[i {:keys [distance incoming-length outgoing-length] :as corner}]]
                          (let [previous (get corners (mod (dec i) size))
                                next     (get corners (mod (inc i) size))
                                distance (min distance
                                              (get-edge-limit incoming-length previous)
                                              (get-edge-limit outgoing-length next))]
                            [i (get-arc corner distance)])))
                   corners)]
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
