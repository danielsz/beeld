(ns beeld.config
  (:import [java.net URL URLConnection]))

(def ^:private default-http-options
  {:connection-timeout 5000
   :socket-timeout 30000})

(def ^:dynamic *http-options* {})

(defn http-options []
  (merge default-http-options *http-options*))

(defn url-connection [^URL x]
  (let [^URLConnection conn (.openConnection x)
        {:keys [connection-timeout socket-timeout]} (http-options)]
    (.setConnectTimeout conn connection-timeout)
    (.setReadTimeout conn socket-timeout)
    conn))
