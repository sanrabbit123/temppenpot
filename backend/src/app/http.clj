;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns app.http
  (:require
   [environ.core :refer [env]]
   [app.auth.oidc :as-alias oidc]
   [app.common.data :as d]
   [app.common.logging :as l]
   [app.common.schema :as sm]
   [app.common.transit :as t]
   [app.db :as-alias db]
   [app.http.access-token :as actoken]
   [app.http.assets :as-alias assets]
   [app.http.awsns :as-alias awsns]
   [app.http.debug :as-alias debug]
   [app.http.errors :as errors]
   [app.http.management :as mgmt]
   [app.http.middleware :as mw]
   [app.http.session :as session]
   [app.http.websocket :as-alias ws]
   [app.main :as-alias main]
   [app.metrics :as mtx]
   [app.rpc :as-alias rpc]
   [app.rpc.doc :as-alias rpc.doc]
   [app.rpc.commands.profile :as profile]
   [app.rpc.commands.auth :as auth]
   [app.auth :as authn]
   [app.setup :as-alias setup]
   [integrant.core :as ig]
   [reitit.core :as r]
   [reitit.middleware :as rr]
   [yetti.adapter :as yt]
   [yetti.request :as yreq]
   [app.common.json :as json]
   [app.config :as config]
   [app.tokens :as tokens]
   [app.common.time :as ct]
   [cuerdas.core :as str]
   [yetti.response :as-alias yres]
   [clojure.java.shell :as sh])
   (:import [org.im4java.process ProcessStarter])
   )

(declare router-handler)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; HTTP SERVER
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;


(defn- configure-im4java-v7!
  "Force enable ImageMagick v7 mode for im4java"
  []
  (try
    ;; Force set the system property for ImageMagick v7
    (System/setProperty "im4java.useV7" "true")
    (l/inf :hint "Successfully enabled ImageMagick v7 mode for im4java")
    (catch Throwable e
      (l/error e "Failed to enable ImageMagick v7 mode for im4java"))))

(defn- prepend-im4java-toolpath-to-path!
  "IM4JAVA_TOOLPATH 환경 변수가 있으면, im4java의 전역 검색 경로로 설정합니다.
  이는 불안정한 PATH 변조 대신 공식 API를 사용하는 안정적인 방법입니다."
  []
  ;; First, ensure v7 mode is enabled
  (configure-im4java-v7!)
  
  (if-let [toolpath (System/getenv "IM4JAVA_TOOLPATH")]
    (if-not (str/blank? toolpath)
      (try
        (l/inf :hint "IM4JAVA_TOOLPATH found, configuring im4java search path..." :path toolpath)
        ;; (핵심) im4java의 전역 검색 경로를 직접 설정합니다.
        (ProcessStarter/setGlobalSearchPath toolpath)
        (l/inf :hint "Successfully set im4java global search path.")
        
        (catch Throwable e
          (l/error e "Failed to set im4java global search path via API.")))
      (l/warn :hint "IM4JAVA_TOOLPATH is blank, skipping configuration."))
    (l/info :hint "IM4JAVA_TOOLPATH not set, im4java will use system PATH.")))


;; (defn- prepend-im4java-toolpath-to-path!
;;   "
;;   map. If it fails, we log a warning.
;;   "
;;   []
;;   (let [toolpath (System/getenv "IM4JAVA_TOOLPATH")]
;;     (if (and toolpath (not (str/blank? toolpath)))
;;       (do
;;         (l/inf :hint "IM4JAVA_TOOLPATH found" :IM4JAVA_TOOLPATH toolpath)
;;         (println toolpath)
;;         (let [current-path (or (System/getenv "PATH") "")
;;               separator java.io.File/pathSeparator
;;               new-path (str toolpath separator current-path)]
;;           (try
;;             ;; Try mutate the unmodifiable map's backing map (HotSpot/OpenJDK)
;;             (let [env (System/getenv)
;;                   cls (.getClass env)
;;                   field (.getDeclaredField cls "m")]
;;               (.setAccessible field true)
;;               (let [m (.get field env)]
;;                 (.put ^java.util.Map m "PATH" new-path)))
;;           (catch Throwable e1
;;             (try
;;               (let [pe-class (Class/forName "java.lang.ProcessEnvironment")
;;                     theEnvField (.getDeclaredField pe-class "theEnvironment")]
;;                 (.setAccessible theEnvField true)
;;                 (let [envmap (.get theEnvField nil)]
;;                   (.put ^java.util.Map envmap "PATH" new-path))
;;                 (let [theCIField (.getDeclaredField pe-class "theCaseInsensitiveEnvironment")]
;;                   (.setAccessible theCIField true)
;;                   (let [envmap2 (.get theCIField nil)]
;;                     (.put ^java.util.Map envmap2 "PATH" new-path))))
;;             (catch Throwable e2
;;               (l/warn "Failed to prepend IM4JAVA_TOOLPATH to PATH; child processes may not see magick"
;;                       {:IM4JAVA_TOOLPATH toolpath
;;                         :cause1 (str e1)
;;                         :cause2 (str e2)}))
;;                         )
;;                         )
;;                         )
;;         (l/inf :hint "IM4JAVA_TOOLPATH applied to PATH" :IM4JAVA_TOOLPATH toolpath)
;;         )
;;       (l/inf :hint "IM4JAVA_TOOLPATH not set")))))


(defn wrap-force-dynamic-cors
  "A permissive CORS middleware that dynamically reflects the origin from an env var."
  [handler]
  (fn [request]
    ;; 1. 'FRONTEND_ORIGIN' 환경 변수에서 허용할 출처를 읽어옵니다.
    (let [allowed-origin (env :penpot-public-uri) 
          
          ;; 2. 공통적으로 사용할 CORS 헤더 맵을 정의합니다.
          cors-headers {"access-control-allow-origin" allowed-origin ;; <- 환경 변수 값을 동적으로 사용
                        "access-control-allow-methods" "GET, POST, PUT, DELETE, PATCH, OPTIONS"
                        "access-control-allow-headers" "Content-Type, Authorization, X-Frontend-Version, X-Requested-With, Accept, Baggage, Sentry-Trace, Referer, Sec-Ch-Ua, Sec-Ch-Ua-Mobile, Sec-Ch-Ua-Platform, User-Agent, X-Event-Origin, X-External-Session-Id, X-Frontend-Version, Date, Access-Control-Allow-Credentials, Access-Control-Allow-Headers, Access-Control-Allow-Methods, Access-Control-Allow-Origin, Accept-Encoding, Accept-Language, Host, Origin, Connection, Set-Cookie"
                        "access-control-allow-credentials" "true"}]
      
      (if (= :options (yreq/method request))
        ;; 3. Preflight 요청(OPTIONS)이면, CORS 헤더와 함께 즉시 204 응답을 보냅니다.
        {::yres/status 204
         ::yres/headers cors-headers}
        
        ;; 4. 일반 요청(GET, POST 등)이면, 원래 응답에 CORS 헤더를 덧붙여 보냅니다.
        (let [response (handler request)]
          (update response ::yres/headers merge cors-headers))))))


(def default-params
  {::port (if-let [p (env :injection-port)]
            (Integer/parseInt p)
            0)
   ::host "0.0.0.0"
   ::max-body-size 31457280              ; default  30 MiB
   ::max-multipart-body-size 367001600}) ; default 350 MiB

(defmethod ig/expand-key ::server
  [k v]
  {k (merge default-params (d/without-nils v))})

(def ^:private schema:server-params
  [:map
   [::port ::sm/int]
   [::host ::sm/text]
   [::io-threads {:optional true} ::sm/int]
   [::max-worker-threads {:optional true} ::sm/int]
   [::max-body-size {:optional true} ::sm/int]
   [::max-multipart-body-size {:optional true} ::sm/int]
   [::router {:optional true} [:fn r/router?]]
   [::handler {:optional true} ::sm/fn]])

(defmethod ig/assert-key ::server
  [_ params]
  (assert (sm/check schema:server-params params)))

(defmethod ig/init-key ::server
  [_ {:keys [::handler ::router ::host ::port ::mtx/metrics] :as cfg}]
  (l/info :hint "starting http server" :port port :host host)
  (let [on-dispatch
        (fn [_ start-at-ns]
          (let [timing (- (System/nanoTime) start-at-ns)
                timing (int (/ timing 1000000))]
            (mtx/run! metrics
                      :id :http-server-dispatch-timing
                      :val timing)))

        options
        {:http/port port
         :http/host host
         :http/max-body-size (::max-body-size cfg)
         :http/max-multipart-body-size (::max-multipart-body-size cfg)
         :xnio/direct-buffers false
         :xnio/io-threads (::io-threads cfg)
         :xnio/max-worker-threads (::max-worker-threads cfg)
         :ring/compat :ring2
         :events/on-dispatch on-dispatch
         :socket/backlog 4069}

        original-handler
        (cond
          (some? router)
          (router-handler router)
          (some? handler)
          handler
          :else
          (throw (UnsupportedOperationException. "handler or router are required")))

        internal-handler (fn [req]
                           (when (= (yreq/path req) "/internal/config/update-public-uri")
                             (with-open [reader (-> req yreq/body (java.io.InputStreamReader.) (java.io.BufferedReader.))]
                               (let [data (json/read reader :key-fn keyword) ;; <- 올바른 함수 사용
                                     new-uri (:publicUri data)]
                                 (when new-uri
                                   (config/set-public-uri! new-uri))
                                 {::yres/status 204}))))

        combined-handler (fn [request]
                           (or (internal-handler request)
                               (original-handler request)))

        ; server (yt/server handler (d/without-nils options))
        server (yt/server combined-handler (d/without-nils options))
        started-server (yt/start! server)]

    (let [actual-port (-> started-server
                          .getListenerInfo
                          first
                          .getAddress
                          .getPort)]
      (println (str "PENPOT_PORT::" actual-port)))

    (prepend-im4java-toolpath-to-path!)


    ;(assoc cfg ::server (yt/start! server))))
    (assoc cfg ::server started-server)))

(defmethod ig/halt-key! ::server
  [_ {:keys [::server ::port] :as cfg}]
  (l/info :msg "stopping http server" :port port)
  (yt/stop! server))

(defn- not-found-handler
  [_]
  {::yres/status 404})

(defn- router-handler
  [router]
  (letfn [(resolve-handler [request]
            (if-let [match (r/match-by-path router (yreq/path request))]
              (let [params  (:path-params match)
                    result  (:result match)
                    handler (or (:handler result) not-found-handler)
                    request (assoc request :path-params params)]
                (partial handler request))
              (partial not-found-handler request)))

          (on-error [cause request]
            (let [{:keys [::yres/body] :as response} (errors/handle cause request)]
              (cond-> response
                (map? body)
                (-> (update ::yres/headers assoc "content-type" "application/transit+json")
                    (assoc ::yres/body (t/encode-str body {:type :json-verbose}))))))]

    (fn [request]
      (let [handler (resolve-handler request)]
        (try
          (handler)
          (catch Throwable cause
            (on-error cause request)))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; HTTP ROUTER
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(def ^:private schema:routes
  [:vector :any])

(def ^:private schema:router-params
  [:map
   [::ws/routes schema:routes]
   [::rpc/routes schema:routes]
   [::rpc.doc/routes schema:routes]
   [::oidc/routes schema:routes]
   [::assets/routes schema:routes]
   [::debug/routes schema:routes]
   [::mtx/routes schema:routes]
   [::awsns/routes schema:routes]
   [::mgmt/routes schema:routes]
   ::session/manager
   ::setup/props
   ::db/pool])

(defmethod ig/assert-key ::router
  [_ params]
  (assert (sm/check schema:router-params params)))

(defmethod ig/init-key ::router
  [_ cfg]
  (rr/router
   [
    ["" {:middleware [[wrap-force-dynamic-cors]
                      [mw/server-timing]
                      [mw/params]
                      [mw/format-response]
                      [session/soft-auth cfg]
                      [actoken/soft-auth cfg]
                      [mw/parse-request]
                      [mw/errors errors/handle]
                      [mw/restrict-methods]]}

     (::mtx/routes cfg)
     (::assets/routes cfg)
     (::debug/routes cfg)

    ["/api/kkk/login-width-password"
     {:handler (fn [request]
           (let [
             params      (or (:body-params request) (:params request) {})
             email       (:email params)
             conn        (::db/pool cfg)
             profile     (profile/get-profile-by-email conn (profile/clean-email email))
             uid         (:id profile)
             token       (tokens/generate (::setup/props cfg)
                           {:iss "authentication"
                            :iat (ct/now)
                            :uid uid})
             body        {:status "ok" :token token :params params}
             base        {::yres/status 200
                          ::yres/headers {"auth-token" token}
                          ::yres/body body}
             cookie-name (or (config/get :auth-token-cookie-name) "auth-token")
             response    (assoc base :cookies {cookie-name {:path "/" :value token :http-only false}})]
          response))}]


    ["/api/ttt/repare-register"
     {:middleware [[session/authz cfg]
                   [actoken/authz cfg]]
      :handler (fn [request]
         (let [
           params      (or (:body-params request) (:params request) {})
           fullname    (:fullname params)
           email       (profile/clean-email (:email params))
           password    (:password params)
           pwd         (when password (authn/derive-password password))
           conn-pool   (::db/pool cfg)
           profile-params {
             :fullname fullname
             :email email
             :password (or pwd "!")
             :backend "penpot"
             :is-active true}

          ;;  profile (try
          ;;     (db/tx-run! {::db/pool conn-pool}
          ;;                       (fn [{::db/keys [conn] :as system}]
          ;;                         (profile/get-profile-by-email conn email)))
          ;;  (catch Throwable e
          ;;     (db/tx-run! {::db/pool conn-pool}
          ;;             (fn [{::db/keys [conn] :as system}]
          ;;               (let [p (try
          ;;                         (auth/create-profile! conn profile-params)
          ;;                         (catch org.postgresql.util.PSQLException e
          ;;                           (profile/get-profile-by-email conn email)))]
          ;;                 (try
          ;;                   (auth/create-profile-rels! conn p)
          ;;                   (catch Throwable e
          ;;                     (l/error :hint "create-profile-rels! failed in tx" :cause e)
          ;;                     p)))))
          ;;  ))

           profile (db/tx-run! {::db/pool conn-pool}
                      (fn [{::db/keys [conn] :as system}]
                        (let [p (try
                                  (auth/create-profile! conn profile-params)
                                  (catch org.postgresql.util.PSQLException e
                                    (profile/get-profile-by-email conn email)))]
                          (try
                            (auth/create-profile-rels! conn p)
                            (catch Throwable e
                              (l/error :hint "create-profile-rels! failed in tx" :cause e)
                              p)))))

           uid (:id profile)
           token (tokens/generate (::setup/props cfg)
                  {:iss "authentication"
                   :iat (ct/now)
                   :uid uid})

          ;; Use session/create-fn to write session and attach cookies consistently
          body {:status "ok" :profile (profile/strip-private-attrs profile)}
          base {::yres/status 200
                ::yres/body body}
            ;; create-fn writes the session and attaches both auth-token and auth-data cookies
          response ((session/create-fn cfg uid) request base)
            ;; extract token from cookie set by create-fn and reflect in header/body
          cookie-name (or (config/get :auth-token-cookie-name) "auth-token")
          token (get-in response [:cookies cookie-name :value])
          response (-> response
            (update ::yres/headers assoc "auth-token" token)
            (assoc ::yres/body (assoc body :token token)))]
     response))}]


    ["/api/kkk/repare-register"
     {:middleware [[session/authz cfg]
                   [actoken/authz cfg]]
      :handler (fn [request]
         (let [
           params      (or (:body-params request) (:params request) {})
           fullname    (:fullname params)
           email       (profile/clean-email (:email params))
           password    (:password params)
           pwd         (when password (authn/derive-password password))
           conn-pool   (::db/pool cfg)
           profile-params {
             :fullname fullname
             :email email
             :password (or pwd "!")
             :backend "penpot"
             :is-active true}

           profile (let [existing-profile 
                           (try
                             (db/tx-run! {::db/pool conn-pool}
                                         (fn [{::db/keys [conn] :as system}]
                                           (profile/get-profile-by-email conn email)))
                             (catch Throwable e
                               (l/warn :hint "Failed to get profile by email" :email email :cause e)
                               nil))]
                       (if existing-profile
                         existing-profile
                         ;; 프로필이 없으면 새로 생성
                         (db/tx-run! {::db/pool conn-pool}
                                     (fn [{::db/keys [conn] :as system}]
                                       (let [p (try
                                                 (auth/create-profile! conn profile-params)
                                                 (catch org.postgresql.util.PSQLException e
                                                   ;; 동시성 문제로 이미 생성되었을 수 있음
                                                   (profile/get-profile-by-email conn email)))]
                                         (try
                                           (auth/create-profile-rels! conn p)
                                           (catch Throwable e
                                             (l/error :hint "create-profile-rels! failed in tx" :cause e)
                                             p)))))))

          ;;  profile (db/tx-run! {::db/pool conn-pool}
          ;;             (fn [{::db/keys [conn] :as system}]
          ;;               (let [p (try
          ;;                         (auth/create-profile! conn profile-params)
          ;;                         (catch org.postgresql.util.PSQLException e
          ;;                           (profile/get-profile-by-email conn email)))]
          ;;                 (try
          ;;                   (auth/create-profile-rels! conn p)
          ;;                   (catch Throwable e
          ;;                     (l/error :hint "create-profile-rels! failed in tx" :cause e)
          ;;                     p)))))

           uid (:id profile)
           token (tokens/generate (::setup/props cfg)
                  {:iss "authentication"
                   :iat (ct/now)
                   :uid uid})

          ;; Use session/create-fn to write session and attach cookies consistently
          body {:status "ok" :profile (profile/strip-private-attrs profile)}
          base {::yres/status 200
                ::yres/body body}
            ;; create-fn writes the session and attaches both auth-token and auth-data cookies
          response ((session/create-fn cfg uid) request base)
            ;; extract token from cookie set by create-fn and reflect in header/body
          cookie-name (or (config/get :auth-token-cookie-name) "auth-token")
          token (get-in response [:cookies cookie-name :value])
          response (-> response
            (update ::yres/headers assoc "auth-token" token)
            (assoc ::yres/body (assoc body :token token)))]
     response))}]


     ["/webhooks"
      (::awsns/routes cfg)]

     ["/management"
      (::mgmt/routes cfg)]

     (::ws/routes cfg)

     ["/api" {:middleware [[mw/cors]]}
      (::oidc/routes cfg)
      (::rpc.doc/routes cfg)
      (::rpc/routes cfg)]]]))

