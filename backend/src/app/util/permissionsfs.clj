;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns app.util.permissionsfs
  "Cross-platform filesystem utilities for handling OS-specific file operations"
  (:require
   [datoteka.fs :as fs]
   [datoteka.proto :as pt])
  (:import
   java.nio.file.Files
   java.nio.file.Path
   java.nio.file.Paths
   java.nio.file.attribute.FileAttribute
   java.nio.file.attribute.PosixFilePermissions))

(set! *warn-on-reflection* true)

;; --- System Variables (copied from datoteka.fs) ---

(def ^:dynamic *cwd* (pt/-path (.getCanonicalPath (java.io.File. "."))))
(def ^:dynamic *sep* (System/getProperty "file.separator"))
(def ^:dynamic *home* (pt/-path (System/getProperty "user.home")))

;; --- Helper Functions (copied from datoteka.fs) ---

(defn make-permissions
  "Generate a array of `FileAttribute` instances
  generated from `rwxr-xr-x` kind of expressions."
  [^String expr]
  (let [perms (PosixFilePermissions/fromString expr)
        attr  (PosixFilePermissions/asFileAttribute perms)]
    (into-array FileAttribute [attr])))

;; --- Main Functions ---

(defn make-permissions-cross-platform
  "Generate a array of `FileAttribute` instances from permission expressions.
  Cross-platform version that returns empty array on Windows."
  [^String expr]
  (let [os-name (System/getProperty "os.name")
        is-windows (and os-name (.startsWith (.toLowerCase os-name) "windows"))]
    (if is-windows
      ;; Windows: 권한 없이 생성
      (make-array FileAttribute 0)
      ;; Mac/Linux: POSIX 권한 사용
      (make-permissions expr))))

(defn create-dir
  "Create a new directory with all its parents if they does not exists.
  Cross-platform version that skips POSIX permissions on Windows."
  [path & {:keys [perms] :or {perms "rwxr-xr-x"}}]
  (let [os-name (System/getProperty "os.name")
        is-windows (and os-name (.startsWith (.toLowerCase os-name) "windows"))
        ;; 더 안전한 Path 객체 생성 방법 사용
        ^Path path-obj (try
                         ;; 먼저 Java Paths.get 시도 (더 안전함)
                         (Paths/get (str path) (make-array String 0))
                         (catch Exception _
                           ;; 실패 시 datoteka 방식으로 fallback
                           (pt/-path path)))
        attrs (if is-windows
                ;; Windows: 권한 없이 생성
                (make-array FileAttribute 0)
                ;; Mac/Linux: POSIX 권한 사용
                (make-permissions perms))]
    (try
      (Files/createDirectories path-obj attrs)
      (catch Exception e
        ;; 디렉토리 생성 실패 시 자세한 에러 정보 제공
        (throw (ex-info (str "Failed to create directory: " (str path-obj))
                        {:path (str path-obj)
                         :original-path (str path)
                         :is-windows is-windows
                         :error-message (.getMessage e)}
                        e))))))

(defn- windows-absolute-path?
  "Check if path is absolute on Windows"
  [^String path]
  (and (>= (count path) 3)
       (Character/isLetter (nth path 0))
       (= (nth path 1) \:)
       (or (= (nth path 2) \\) (= (nth path 2) \/))))

(defn normalize
  "Cross-platform normalize the path with proper Windows absolute path handling."
  [path]
  (let [^String path (str (.normalize ^Path (pt/-path path)))
        os-name (System/getProperty "os.name")
        is-windows (and os-name (.startsWith (.toLowerCase os-name) "windows"))
        ;; Windows에서는 슬래시를 백슬래시로 변환
        normalized-path (if is-windows
                          (.replace path "/" "\\")
                          path)]
    (cond
      (= normalized-path "~")
      (pt/-path *home*)

      (.startsWith normalized-path (str "~" *sep*))
      (pt/-path (.replace normalized-path "~" ^String (.toString ^Object *home*)))

      ;; Windows: 절대 경로 판별 (드라이브 문자 또는 UNC 경로)
      is-windows
      (if (or (windows-absolute-path? normalized-path)
              (.startsWith normalized-path "\\\\"))  ; UNC path like \\server\share
        (pt/-path normalized-path)  ; 이미 절대 경로
        (pt/-path (str *cwd* *sep* normalized-path)))  ; 상대 경로를 절대 경로로 변환

      ;; Mac/Linux: 원래 datoteka.fs 로직 사용
      (not (.startsWith normalized-path *sep*))
      (pt/-path (str *cwd* *sep* normalized-path))

      :else (pt/-path normalized-path))))