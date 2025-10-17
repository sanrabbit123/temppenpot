;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns app.storage.fs
  (:require
   [app.common.exceptions :as ex]
   [app.common.schema :as sm]
   [app.common.uri :as u]
   [app.storage :as-alias sto]
   [app.storage.impl :as impl]
   [app.util.permissionsfs :as pfs]
   [cuerdas.core :as str]
   [datoteka.fs :as fs]
   [datoteka.io :as io]
   [integrant.core :as ig])
  (:import
   java.io.InputStream
   java.io.OutputStream
   java.nio.file.Files
   java.nio.file.Path
   java.nio.file.attribute.FileAttribute))

(set! *warn-on-reflection* true)

(require '[clojure.string :as s]) ; [변경] :as str -> :as s

(defn path-after-assets
  "문자열 `s`에서 'assets' 라는 세그먼트를 찾아 그 다음 세그먼트들만
   '/'로 이어서 반환합니다.
   옵션:
     :include-assets?  true이면 'assets' 자체도 결과에 포함
     :leading-slash?   true이면 결과 앞에 '/' 붙임 (기본 true)
     :case-insensitive? true이면 'Assets' 같은 대소문자 차이도 허용
     :fallback         :empty (기본) -> '' 반환, :original -> 원본 s 반환
   출력에는 '백슬래시)를 사용하지 않습니다."
  [path & {:keys [include-assets? leading-slash? case-insensitive? fallback] ; [변경] s -> path 로 변경
         :or {include-assets? false leading-slash? true case-insensitive? false fallback :empty}}]
  (let [norm (-> path ; [변경]
                 str ; clojure.core/str을 사용하도록 명확히 함
                 ;; 윈도우 백슬래시를 슬래시로 변환
                 (s/replace "\\" "/") ; [변경]
                 ;; 중복 슬래시를 하나로
                 (s/replace #"//+" "/")) ; [변경]
        ;; 분절
        segs (vec (s/split norm #"/")) ; [변경]
        ;; 비교 함수 (옵션으로 대소문자 무시)
        match-fn (fn [seg]
                   (if case-insensitive?
                     (= (s/lower-case seg) "assets") ; [변경]
                     (= seg "assets")))
        ;; assets와 정확히 일치하는 첫 인덱스
        idx (first (keep-indexed (fn [i seg] (when (match-fn seg) i)) segs))]
    (if (nil? idx)
      (case fallback
        :original norm
        ;; 기본 :empty
        "")
      (let [start (if include-assets? idx (inc idx))
            tail  (subvec segs (min start (count segs)))]
        (let [joined (s/join "/" (filter (complement s/blank?) tail))] ; [변경]
          (cond
            (s/blank? joined) "" ; [변경]
            leading-slash? (str "/assets/" joined)
            :else joined))))))

;; --- BACKEND INIT

(defmethod ig/assert-key ::backend
  [_ params]
  ;; FIXME:  path (?)
  (assert (string? (::directory params))))

(defmethod ig/init-key ::backend
  [_ cfg]
  ;; Return a valid backend data structure only if all optional
  ;; parameters are provided.
  (when (string? (::directory cfg))
    (let [raw-dir (::directory cfg)
          os-name (System/getProperty "os.name")
          is-windows (and os-name (.startsWith (.toLowerCase os-name) "windows"))
          dir (if is-windows
                ;; Windows: 더 엄격한 절대경로 검사
                (if (and (>= (count raw-dir) 3)  ; 최소 "C:\" 길이
                         (Character/isLetter (nth raw-dir 0))  ; 첫 번째 문자가 드라이브 문자
                         (= (nth raw-dir 1) \:)  ; 두 번째 문자가 콜론
                         (or (= (nth raw-dir 2) \\) (= (nth raw-dir 2) \/)))  ; 세 번째 문자가 슬래시
                  (fs/path raw-dir)
                  (pfs/normalize raw-dir))
                ;; Mac/Linux: 기존 방식 사용
                (fs/normalize raw-dir))
          http-path (path-after-assets dir :leading-slash? true)]
      (assoc cfg
             ::sto/type :fs
             ::directory (str dir)
             ::uri (u/uri http-path)))))

(def ^:private schema:backend
  [:map {:title "fs-backend"}
   [::directory :string]
   [::uri ::sm/uri]
   [::sto/type [:= :fs]]])

(sm/register! ::backend schema:backend)

(def ^:private valid-backend?
  (sm/validator schema:backend))

;; --- API IMPL

(defmethod impl/put-object :fs
  [backend {:keys [id] :as object} content]
  (assert (valid-backend? backend) "expected a valid backend instance")
  (let [base (fs/path (::directory backend))
        path (fs/path (impl/id->path id))
        joined (fs/join base path)
        os-name (System/getProperty "os.name")
        is-windows (and os-name (.startsWith (.toLowerCase os-name) "windows"))
        full (if is-windows
               ;; Windows: pfs/normalize 사용 (읽기와 동일)
               (pfs/normalize joined)
               ;; Mac/Linux: fs/normalize 사용 (읽기와 동일)
               (fs/normalize joined))]

    (when-not (fs/exists? (fs/parent full))
      (pfs/create-dir (fs/parent full)))

    (with-open [^InputStream src (io/input-stream content)]
      (with-open [^OutputStream dst (io/output-stream full)]
        (io/copy src dst)))

    object))

(defmethod impl/get-object-data :fs
  [backend {:keys [id] :as object}]
  (assert (valid-backend? backend) "expected a valid backend instance")
  (let [^Path base (fs/path (::directory backend))
        ^Path path (fs/path (impl/id->path id))
        ^Path joined (fs/join base path)
        
        os-name (System/getProperty "os.name")
        is-windows (and os-name (.startsWith (.toLowerCase os-name) "windows"))
        ^Path full (if is-windows
                     ;; Windows: join 결과가 이미 올바르므로 추가 normalize 없이 사용
                     (pfs/normalize joined)
                     ;; Mac/Linux: 기존 방식 사용
                     (fs/normalize joined))]
    (when-not (fs/exists? full)
      (ex/raise :type :internal
                :code :filesystem-object-does-not-exists
                :path (str full)))
    (io/input-stream full)))

(defmethod impl/get-object-bytes :fs
  [backend object]
  (with-open [^InputStream input (impl/get-object-data backend object)]
    (io/read input)))

(defmethod impl/get-object-url :fs
  [{:keys [::uri] :as backend} {:keys [id] :as object} _]
  (assert (valid-backend? backend) "expected a valid backend instance")
  (update uri :path
          (fn [existing]
            (if (str/ends-with? existing "/")
              (str existing (impl/id->path id))
              (str existing "/" (impl/id->path id))))))

(defmethod impl/del-object :fs
  [backend {:keys [id] :as object}]
  (assert (valid-backend? backend) "expected a valid backend instance")
  (let [base (fs/path (::directory backend))
        path (fs/path (impl/id->path id))
        path (fs/join base path)]
    (Files/deleteIfExists ^Path path)))

(defmethod impl/del-objects-in-bulk :fs
  [backend ids]
  (assert (valid-backend? backend) "expected a valid backend instance")
  (let [base (fs/path (::directory backend))]
    (doseq [id ids]
      (let [path (fs/path (impl/id->path id))
            path (fs/join base path)]
        (Files/deleteIfExists ^Path path)))))
