;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns app.media
  "Media & Font postprocessing."
  (:require
   [app.common.data :as d]
   [app.common.data.macros :as dm]
   [app.common.exceptions :as ex]
   [app.common.logging :as l]
   [app.common.media :as cm]
   [app.common.schema :as sm]
   [app.common.schema.openapi :as-alias oapi]
   [app.common.time :as ct]
   [app.config :as cf]
   [app.db :as-alias db]
   [app.storage :as-alias sto]
   [app.storage.tmp :as tmp]
   [buddy.core.bytes :as bb]
   [buddy.core.codecs :as bc]
   [clojure.java.shell :as sh]
   [clojure.string]
   [clojure.xml :as xml]
   [cuerdas.core :as str]
   [datoteka.fs :as fs]
   [datoteka.io :as io])
  (:import
   clojure.lang.XMLHandler
   java.io.InputStream
   javax.xml.XMLConstants
   javax.xml.parsers.SAXParserFactory
   org.apache.commons.io.IOUtils
   org.im4java.core.ConvertCmd
   org.im4java.core.IMOperation
   org.im4java.core.Info))

;; ========================================
;; STANDALONE PYTHON3 + FONTTOOLS CONFIG
;; ========================================

(defn- get-python3-path
  "Get standalone Python3 path from environment variable PYTHON3_EXEC"
  []
  (let [python3 (System/getenv "PYTHON3_EXEC")]
    (when-not python3
      (ex/raise :type :internal
                :code :python3-not-configured
                :hint "PYTHON3_EXEC environment variable is not set"))
    python3))

(defn- run-python-fonttools-script
  "Run fonttools Python script using standalone Python3"
  [script-content]
  (let [python3     (get-python3-path)
        script-file (tmp/tempfile :prefix "penpot.fonttools." :suffix ".py")
        _           (spit (str script-file) script-content)]
    (try
      (let [result (sh/sh python3 (str script-file))]
        (fs/delete script-file)
        result)
      (catch Exception e
        (fs/delete script-file)
        (throw e)))))


;; ========================================
;; ORIGINAL CODE (SCHEMA & VALIDATION)
;; ========================================

(def schema:upload
  [:map {:title "Upload"}
   [:filename :string]
   [:size ::sm/int]
   [:path ::fs/path]
   [:mtype {:optional true} :string]
   [:headers {:optional true}
    [:map-of :string :string]]])

(def ^:private schema:input
  [:map {:title "Input"}
   [:path ::fs/path]
   [:mtype {:optional true} ::sm/text]])

(def ^:private check-input
  (sm/check-fn schema:input))

(defn validate-media-type!
  ([upload] (validate-media-type! upload cm/image-types))
  ([upload allowed]
   (when-not (contains? allowed (:mtype upload))
     (ex/raise :type :validation
               :code :media-type-not-allowed
               :hint "Seems like you are uploading an invalid media object"))

   upload))

(defn validate-media-size!
  [upload]
  (let [max-size (cf/get :media-max-file-size)]
    (when (> (:size upload) max-size)
      (ex/raise :type :restriction
                :code :media-max-file-size-reached
                :hint (str/ffmt "the uploaded file size % is greater than the maximum %"
                                (:size upload)
                                max-size)))
    upload))

(defmulti process :cmd)
(defmulti process-error class)

(defmethod process :default
  [{:keys [cmd] :as params}]
  (ex/raise :type :internal
            :code :not-implemented
            :hint (str/fmt "No impl found for process cmd: %s" cmd)))

(defmethod process-error :default
  [error]
  (throw error))

(defn run
  [params]
  (try
    (process params)
    (catch Throwable e
      (process-error e))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; SVG PARSING
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn- secure-parser-factory
  [^InputStream input ^XMLHandler handler]
  (.. (doto (SAXParserFactory/newInstance)
        (.setFeature XMLConstants/FEATURE_SECURE_PROCESSING true)
        (.setFeature "http://apache.org/xml/features/disallow-doctype-decl" true))
      (newSAXParser)
      (parse input handler)))

(defn- strip-doctype
  [data]
  (cond-> data
    (str/includes? data "<!DOCTYPE")
    (str/replace #"<\!DOCTYPE[^>]*>" "")))

(defn- parse-svg
  [text]
  (let [text (strip-doctype text)]
    (dm/with-open [istream (IOUtils/toInputStream ^String text "UTF-8")]
      (xml/parse istream secure-parser-factory))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; IMAGE THUMBNAILS
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(def ^:private schema:thumbnail-params
  [:map {:title "ThumbnailParams"}
   [:input schema:input]
   [:format [:enum :jpeg :webp :png]]
   [:quality [:int {:min 1 :max 100}]]
   [:width :int]
   [:height :int]])

(def ^:private check-thumbnail-params
  (sm/check-fn schema:thumbnail-params))

;; Related info on how thumbnails generation
;;  http://www.imagemagick.org/Usage/thumbnails/

(defn- generic-process
  [{:keys [input format operation] :as params}]
  (let [{:keys [path mtype]} input
        format (or (cm/mtype->format mtype) format)
        ext    (cm/format->extension format)
        tmp    (tmp/tempfile :prefix "penpot.media." :suffix ext)
        os-name (System/getProperty "os.name")
        is-windows (and os-name (.startsWith (.toLowerCase os-name) "windows"))
        ;; Windows에서만 경로 변환, Mac/Linux는 기존 방식 유지
        processed-paths (if is-windows
                          [(.replace (str path) "\\" "/") (.replace (str tmp) "\\" "/")]
                          [(str path) (str tmp)])]

    ;; Log ImageMagick v7 mode status
    (l/trace :hint "ImageMagick v7 mode enabled:" :v7-enabled (System/getProperty "im4java.useV7"))
    
    (try
      (doto (ConvertCmd.)
        (.run operation (into-array processed-paths)))
      (catch Exception e
        ;; Windows에서만 추가 에러 정보 로깅
        (when is-windows
          (l/error "ImageMagick conversion failed on Windows" 
                   {:error (.getMessage e)
                    :original-path (str path)
                    :original-temp (str tmp)
                    :processed-paths processed-paths}))
        (throw e)))

    (assoc params
           :format format
           :mtype  (cm/format->mtype format)
           :size   (fs/size tmp)
           :data   tmp)))

(defmethod process :generic-thumbnail
  [params]
  (let [{:keys [quality width height] :as params}
        (check-thumbnail-params params)

        operation
        (doto (IMOperation.)
          (.addImage)
          (.autoOrient)
          (.strip)
          (.thumbnail ^Integer (int width) ^Integer (int height) ">")
          (.quality (double quality))
          (.addImage))]

    (generic-process (assoc params :operation operation))))

(defmethod process :profile-thumbnail
  [params]
  (let [{:keys [quality width height] :as params}
        (check-thumbnail-params params)

        operation
        (doto (IMOperation.)
          (.addImage)
          (.autoOrient)
          (.strip)
          (.thumbnail ^Integer (int width) ^Integer (int height) "^")
          (.gravity "center")
          (.extent (int width) (int height))
          (.quality (double quality))
          (.addImage))]

    (generic-process (assoc params :operation operation))))

(defn get-basic-info-from-svg
  [{:keys [tag attrs] :as data}]
  (when (not= tag :svg)
    (ex/raise :type :validation
              :code :unable-to-parse-svg
              :hint "uploaded svg has invalid content"))
  (reduce (fn [default f]
            (if-let [res (f attrs)]
              (reduced res)
              default))
          {:width 100 :height 100}
          [(fn parse-width-and-height
             [{:keys [width height]}]
             (when (and (string? width)
                        (string? height))
               (let [width  (d/parse-double width)
                     height (d/parse-double height)]
                 (when (and width height)
                   {:width (int width)
                    :height (int height)}))))
           (fn parse-viewbox
             [{:keys [viewBox]}]
             (let [[x y width height] (->> (str/split viewBox #"\s+" 4)
                                           (map d/parse-double))]
               (when (and x y width height)
                 {:width (int width)
                  :height (int height)})))]))

(defn- get-dimensions-with-orientation [^String path]
  ;; ImageMagick 7.x에서는 magick identify 사용
  ;; If we are processing an animated gif we use the first frame with -scene 0
  (let [os-name (System/getProperty "os.name")
        is-windows (and os-name (.startsWith (.toLowerCase os-name) "windows"))
        ;; ImageMagick 7.x 통일: 모든 OS에서 magick identify 사용
        magick-cmd (if is-windows "magick.exe" "magick")
        processed-path (if is-windows (.replace path "\\" "/") path)
        dim-result (sh/sh magick-cmd "identify" "-format" "%w %h\n" processed-path)
        ;; ImageMagick 7.x에서 orientation 속성 확인 - 여러 방법 시도
        orient-result (sh/sh magick-cmd "identify" "-format" "%[orientation]\n" processed-path)]
    (if (and (= 0 (:exit dim-result))
             (= 0 (:exit orient-result)))
      (let [[w h] (-> (:out dim-result)
                      str/trim
                      (clojure.string/split #"\s+")
                      (->> (mapv #(Integer/parseInt %))))
            orientation (-> orient-result :out str/trim)]
        ;; ImageMagick 7.x orientation 값들 처리
        (case orientation
          ("RightTop" "LeftBottom" "6" "8") {:width h :height w} ; 90도 또는 270도 회전
          {:width w :height h}))         ; 정상, Undefined, 또는 기타 방향
      ;; 실패 시 fallback 없이 nil 반환 (im4java가 처리)
      (do
        (l/warn "ImageMagick 7.x identify command failed, will fallback to im4java" 
                {:dim-exit (:exit dim-result)
                 :dim-err (:err dim-result)
                 :orient-exit (:exit orient-result)
                 :orient-err (:err orient-result)
                 :path path
                 :magick-cmd magick-cmd})
        nil))))

(defmethod process :info
  [{:keys [input] :as params}]
  (let [{:keys [path mtype] :as input} (check-input input)]
    (if (= mtype "image/svg+xml")
      (let [info (some-> path slurp parse-svg get-basic-info-from-svg)]
        (when-not info
          (ex/raise :type :validation
                    :code :invalid-svg-file
                    :hint "uploaded svg does not provides dimensions"))
        (merge input info {:ts (ct/now)}))

      (try
        (let [instance (Info. (str path))
              mtype'   (.getProperty instance "Mime type")]
          (when (and (string? mtype)
                     (not= mtype mtype'))
            (ex/raise :type :validation
                      :code :media-type-mismatch
                      :hint (str "Seems like you are uploading a file whose content does not match the extension."
                                 "Expected: " mtype ". Got: " mtype')))
          (let [{:keys [width height]}
                (or (get-dimensions-with-orientation (str path))
                    (do
                      (l/warn "Failed to read image dimensions with orientation; falling back to im4java"
                              {:path path :mtype mtype :file-size (try (fs/size path) (catch Exception _ "unknown"))})
                      (try
                        {:width  (.getPageWidth instance)
                         :height (.getPageHeight instance)}
                        (catch Exception e
                          (l/error "Both ImageMagick and im4java failed to read image dimensions"
                                   {:path path :mtype mtype :error (.getMessage e)})
                          (ex/raise :type :validation
                                    :code :invalid-image-dimensions
                                    :hint "Unable to read image dimensions from uploaded file"
                                    :cause e)))))]
            (assoc input
                   :width  width
                   :height height
                   :ts (ct/now))))
        (catch org.im4java.core.InfoException e
          (l/error "im4java InfoException while processing image"
                   {:path path :mtype mtype :error (.getMessage e)})
          (ex/raise :type :validation
                    :code :invalid-image
                    :hint "Invalid or corrupted image file"
                    :cause e))
        (catch Exception e
          (l/error "Unexpected error while processing image info"
                   {:path path :mtype mtype :error (.getMessage e) :exception-class (.getName (.getClass e))})
          (throw e))))))

(defmethod process-error org.im4java.core.InfoException
  [error]
  (ex/raise :type :validation
            :code :invalid-image
            :hint "invalid image"
            :cause error))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; FONTS - Using Standalone Python3 + fontTools
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defmethod process :generate-fonts
  [{:keys [input] :as params}]
  (letfn [(ttf->otf [data]
          (let [finput  (tmp/tempfile :prefix "penpot.font." :suffix "")
                foutput (fs/path (str finput ".otf"))
                _       (io/write* finput data)
                script  (str "from fontTools.ttLib import TTFont\n"
                              "font = TTFont('" (str finput) "')\n"
                              "font.flavor = None\n"
                              "font.save('" (str foutput) "')")
                res     (run-python-fonttools-script script)]
            (l/debug :hint "ttf->otf conversion" 
                      :input (str finput) 
                      :output (str foutput) 
                      :exit (:exit res)
                      :err (:err res))
            (when (zero? (:exit res))
              foutput)))

          (otf->ttf [data]
            (let [finput  (tmp/tempfile :prefix "penpot.font." :suffix "")
                  foutput (fs/path (str finput ".ttf"))
                  _       (io/write* finput data)
                  script  (str "from fontTools.ttLib import TTFont\n"
                               "font = TTFont('" (str finput) "')\n"
                               "font.flavor = None\n"
                               "font.save('" (str foutput) "')")
                  res     (run-python-fonttools-script script)]
              (l/debug :hint "otf->ttf conversion" 
                       :input (str finput) 
                       :output (str foutput) 
                       :exit (:exit res)
                       :err (:err res))
              (when (zero? (:exit res))
                foutput)))

          (ttf-or-otf->woff [data]
            ;; fontTools를 사용하여 TTF/OTF -> WOFF 변환
            (let [finput  (tmp/tempfile :prefix "penpot.font." :suffix "")
                  foutput (fs/path (str finput ".woff"))
                  _       (io/write* finput data)
                  script  (str "from fontTools.ttLib import TTFont\n"
                               "font = TTFont('" (str finput) "')\n"
                               "font.flavor = 'woff'\n"
                               "font.save('" (str foutput) "')")
                  res     (run-python-fonttools-script script)]
              (l/debug :hint "ttf-or-otf->woff conversion" 
                       :input (str finput) 
                       :output (str foutput) 
                       :exit (:exit res)
                       :err (:err res))
              (when (zero? (:exit res))
                foutput)))

          (woff->sfnt [data]
            ;; fontTools를 사용하여 WOFF -> SFNT (TTF/OTF) 변환
            ;; WOFF를 읽어서 임시 TTF로 변환 후 바이트로 반환
            (let [finput  (tmp/tempfile :prefix "penpot.font." :suffix ".woff")
                  foutput (tmp/tempfile :prefix "penpot.font." :suffix ".ttf")
                  _       (io/write* finput data)
                  script  (str "from fontTools.ttLib import TTFont\n"
                               "font = TTFont('" (str finput) "')\n"
                               "font.flavor = None\n"
                               "font.save('" (str foutput) "')")
                  res     (run-python-fonttools-script script)]
              (l/debug :hint "woff->sfnt conversion" 
                       :input (str finput) 
                       :output (str foutput) 
                       :exit (:exit res)
                       :err (:err res))
              (when (zero? (:exit res))
                (try
                 (let [result (with-open [is (io/input-stream foutput)]
               (IOUtils/toByteArray is))] 
                    (fs/delete foutput)
                    result)
                  (catch Exception e
                    (l/error :hint "Failed to read converted font file" 
                             :output (str foutput) 
                             :error (.getMessage e))
                    nil)))))

          ;; Documented here:
          ;; https://docs.microsoft.com/en-us/typography/opentype/spec/otff#table-directory
          (get-sfnt-type [data]
            (let [buff (bb/slice data 0 4)
                  type (bc/bytes->hex buff)]
              (case type
                "4f54544f" :otf
                "00010000" :ttf
                (ex/raise :type :internal
                          :code :unexpected-data
                          :hint "unexpected font data"))))

          (gen-if-nil [val factory]
            (if (nil? val)
              (factory)
              val))]

    (let [current (into #{} (keys input))]
      (cond
        (contains? current "font/ttf")
        (let [data (get input "font/ttf")]
          (-> input
              (update "font/otf" gen-if-nil #(ttf->otf data))
              (update "font/woff" gen-if-nil #(ttf-or-otf->woff data))))

        (contains? current "font/otf")
        (let [data (get input "font/otf")]
          (-> input
              (update "font/woff" gen-if-nil #(ttf-or-otf->woff data))
              (assoc "font/ttf" (otf->ttf data))))

        (contains? current "font/woff")
        (let [data (get input "font/woff")
              sfnt (woff->sfnt data)]
          (when-not sfnt
            (ex/raise :type :validation
                      :code :invalid-woff-file
                      :hint "invalid woff file"))
          (let [stype (get-sfnt-type sfnt)]
            (cond-> input
              true
              (-> (assoc "font/woff" data))

              (= stype :otf)
              (-> (assoc "font/otf" sfnt)
                  (assoc "font/ttf" (otf->ttf sfnt)))

              (= stype :ttf)
              (-> (assoc "font/otf" (ttf->otf sfnt))
                  (assoc "font/ttf" sfnt)))))))))