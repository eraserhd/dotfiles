;; Reads and closes Firefox tabs through its WebDriver BiDi remote control.
;;   firefox-tabs list          one JSON object per tab: {"url": ...}
;;   firefox-tabs close URL...  closes every tab at those URLs
;;   firefox-tabs dedupe        closes all but the first tab at each URL
;; Firefox's tab ids last only for one session, so each command finds its tabs
;; itself.
(require '[babashka.http-client.websocket :as ws]
         '[cheshire.core :as json])

(def uri (or (System/getenv "FIREFOX_BIDI_URL") "ws://127.0.0.1:9222/session"))

(def pending (atom {}))
(def next-id (atom 0))

(defn- deliver-response [text]
  (let [message (json/parse-string text true)]
    (when-let [p (get @pending (:id message))]
      (swap! pending dissoc (:id message))
      (deliver p message))))

(defn- connect []
  (let [buffer (StringBuilder.)]
    (ws/websocket
     {:uri uri
      :on-message (fn [_ data last?]
                    ;; Long messages arrive in parts.
                    (.append buffer data)
                    (when last?
                      (let [text (str buffer)]
                        (.setLength buffer 0)
                        (deliver-response text))))
      :on-error (fn [_ e] (binding [*out* *err*] (println "websocket error:" (ex-message e))))})))

(defn- command
  "Sends a command and waits for its response; throws on an error response."
  [socket method params timeout-ms]
  (let [id (swap! next-id inc)
        p (promise)]
    (swap! pending assoc id p)
    (ws/send! socket (json/generate-string {:id id :method method :params params}))
    (let [response (deref p timeout-ms ::timeout)]
      (cond
        (= ::timeout response) (throw (ex-info (str method ": no response") {}))
        (= "error" (:type response)) (throw (ex-info (str method ": " (:error response) ": " (:message response)) response))
        :else (:result response)))))

(defn- with-session
  "Runs f with a connected socket inside a session, and always ends the session."
  [f]
  (let [socket (connect)]
    (try
      ;; Firefox asks whether to allow the connection, so give the user time.
      (command socket "session.new" {:capabilities {}} 120000)
      (try
        (f socket)
        (finally
          (command socket "session.end" {} 10000)))
      (finally
        (ws/close! socket)))))

(defn- tabs [socket]
  (:contexts (command socket "browsingContext.getTree" {:maxDepth 0} 30000)))

(defn- close! [socket {:keys [context url]}]
  (command socket "browsingContext.close" {:context context} 30000)
  (println (json/generate-string {:closed url})))

(defn- list-tabs [socket]
  (doseq [{:keys [url]} (tabs socket)]
    (println (json/generate-string {:url url}))))

(defn- close-tabs [socket urls]
  (let [urls (set urls)]
    (doseq [tab (tabs socket) :when (urls (:url tab))]
      (close! socket tab))))

(defn- dedupe-tabs [socket]
  (doseq [[_ [_ & extra]] (group-by :url (tabs socket))
          tab extra]
    (close! socket tab)))

(defn- usage []
  (binding [*out* *err*]
    (println "usage: firefox-tabs list | firefox-tabs close URL... | firefox-tabs dedupe"))
  (System/exit 2))

(let [[cmd & args] *command-line-args*]
  (try
    (case cmd
      "list" (with-session list-tabs)
      "close" (if (seq args) (with-session #(close-tabs % args)) (usage))
      "dedupe" (with-session dedupe-tabs)
      (usage))
    (catch clojure.lang.ExceptionInfo e
      (binding [*out* *err*] (println "firefox-tabs:" (ex-message e)))
      (System/exit 1))))
