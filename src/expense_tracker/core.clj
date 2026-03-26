(ns expense-tracker.core
  (:require [clojure.data.json :as json]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [compojure.core :refer [GET POST defroutes]]
            [compojure.route :as route]
            [hiccup.form :as form]
            [hiccup.page :as page]
            [ring.adapter.jetty :refer [run-jetty]]
            [ring.middleware.defaults :refer [site-defaults wrap-defaults]]
            [ring.util.codec :as codec]
            [ring.util.response :as response])
  (:gen-class))

(import '[java.net URI]
        '[java.net.http HttpClient HttpRequest HttpRequest$BodyPublishers HttpResponse$BodyHandlers]
        '[java.nio.charset StandardCharsets]
        '[java.security MessageDigest]
        '[java.time LocalDate YearMonth]
        '[java.time.format DateTimeFormatter DateTimeParseException]
        '[java.time.format TextStyle]
        '[java.util Base64 Locale UUID])

(def data-file "data/expenses.edn")
(def users-file "data/users.edn")
(def monthly-budget 10000.0)
(def display-date-format (DateTimeFormatter/ofPattern "dd MMM yyyy"))
(def supabase-table "expenses")
(def http-client (HttpClient/newHttpClient))

(declare build-filter-url
         delete-expense-by-id
         expense-from-params
         next-id
         update-expense-by-id)

(defn env
  [name]
  (let [value (System/getenv name)]
    (when-not (str/blank? value) value)))

(defn supabase-config
  []
  (let [url (or (env "SUPABASE_URL")
                (env "NEXT_PUBLIC_SUPABASE_URL"))
        key (or (env "SUPABASE_SECRET_KEY")
                (env "SUPABASE_SERVICE_ROLE_KEY")
                (env "SUPABASE_ANON_KEY")
                (env "NEXT_PUBLIC_SUPABASE_PUBLISHABLE_DEFAULT_KEY")
                (env "NEXT_PUBLIC_SUPABASE_ANON_KEY"))]
    (when (and url key)
      {:url (str/replace url #"/+$" "")
       :key key
       :table (or (env "SUPABASE_EXPENSES_TABLE") supabase-table)})))

(defn supabase-enabled?
  []
  (some? (supabase-config)))

(defn supabase-rest-url
  [{:keys [url table]}]
  (str url "/rest/v1/" table))

(defn supabase-auth-url
  [{:keys [url]} path]
  (str url "/auth/v1" path))

(defn ensure-edn-file!
  [path empty-value]
  (let [file (io/file path)]
    (.mkdirs (.getParentFile file))
    (when-not (.exists file)
      (spit file empty-value))))

(defn read-edn-vector
  [path]
  (ensure-edn-file! path "[]")
  (let [content (slurp path)
        parsed (edn/read-string (if (str/blank? content) "[]" content))]
    (if (vector? parsed) parsed [])))

(defn write-edn-vector!
  [path items]
  (ensure-edn-file! path "[]")
  (spit path (pr-str (vec items))))

(defn read-all-expenses
  []
  (read-edn-vector data-file))

(defn write-expenses!
  [expenses]
  (write-edn-vector! data-file expenses))

(defn read-users
  []
  (read-edn-vector users-file))

(defn write-users!
  [users]
  (write-edn-vector! users-file users))

(defn parse-json-body
  [response-body]
  (when-not (str/blank? response-body)
    (json/read-str response-body :key-fn keyword)))

(defn ex-message-from-body
  [response-body]
  (let [parsed (parse-json-body response-body)]
    (or (:msg parsed)
        (:message parsed)
        (:error_description parsed)
        (:error parsed)
        "Request failed.")))

(defn supabase-request!
  [{:keys [key] :as config} method query body extra-headers]
  (let [query-string (when (seq query) (codec/form-encode query))
        uri (str (supabase-rest-url config) (when query-string (str "?" query-string)))
        builder (HttpRequest/newBuilder (URI/create uri))
        body-publisher (if body
                         (HttpRequest$BodyPublishers/ofString (json/write-str body))
                         (HttpRequest$BodyPublishers/noBody))]
    (.method builder method body-publisher)
    (.header builder "apikey" key)
    (.header builder "Accept" "application/json")
    (when body
      (.header builder "Content-Type" "application/json"))
    (doseq [[header value] extra-headers]
      (.header builder header value))
    (let [response (.send http-client (.build builder) (HttpResponse$BodyHandlers/ofString))
          status (.statusCode response)
          response-body (.body response)]
      (if (<= 200 status 299)
        (parse-json-body response-body)
        (throw (ex-info (ex-message-from-body response-body)
                        {:status status
                         :method method
                         :uri uri
                         :body response-body}))))))

(defn supabase-auth-request!
  [{:keys [key] :as config} path query body]
  (let [query-string (when (seq query) (codec/form-encode query))
        uri (str (supabase-auth-url config path) (when query-string (str "?" query-string)))
        builder (HttpRequest/newBuilder (URI/create uri))]
    (.POST builder (HttpRequest$BodyPublishers/ofString (json/write-str body)))
    (.header builder "apikey" key)
    (.header builder "Accept" "application/json")
    (.header builder "Content-Type" "application/json")
    (let [response (.send http-client (.build builder) (HttpResponse$BodyHandlers/ofString))
          status (.statusCode response)
          response-body (.body response)]
      (if (<= 200 status 299)
        (or (parse-json-body response-body) {})
        (throw (ex-info (ex-message-from-body response-body)
                        {:status status
                         :uri uri
                         :body response-body}))))))

(defn normalize-email
  [value]
  (-> (or value "")
      str/trim
      str/lower-case))

(defn sha256
  [value]
  (let [digest (MessageDigest/getInstance "SHA-256")]
    (.update digest (.getBytes value StandardCharsets/UTF_8))
    (.encodeToString (Base64/getEncoder) (.digest digest))))

(defn random-token
  []
  (str (UUID/randomUUID)))

(defn hash-password
  [password salt]
  (sha256 (str salt ":" password)))

(defn local-user-record
  [email password]
  (let [salt (random-token)]
    {:id (random-token)
     :email (normalize-email email)
     :password-salt salt
     :password-hash (hash-password password salt)}))

(defn find-local-user-by-email
  [email]
  (first (filter #(= (:email %) (normalize-email email)) (read-users))))

(defn create-local-user!
  [email password]
  (if (find-local-user-by-email email)
    (throw (ex-info "An account with that email already exists." {:type :auth/conflict}))
    (let [user (local-user-record email password)]
      (write-users! (conj (read-users) user))
      user)))

(defn authenticate-local-user
  [email password]
  (let [user (find-local-user-by-email email)]
    (when (= (:password-hash user) (hash-password password (:password-salt user)))
      user)))

(defn claim-legacy-local-expenses!
  [user-id]
  (let [expenses (read-all-expenses)]
    (when (and (= 1 (count (read-users)))
               (some #(nil? (:user-id %)) expenses))
      (write-expenses!
       (mapv (fn [expense]
               (if (:user-id expense)
                 expense
                 (assoc expense :user-id user-id)))
             expenses)))))

(defn auth-session-user
  [user source]
  {:id (str (:id user))
   :email (:email user)
   :source source})

(defn register-user!
  [email password]
  (if (supabase-enabled?)
    (let [result (supabase-auth-request! (supabase-config)
                                         "/signup"
                                         {}
                                         {:email (normalize-email email)
                                          :password password})]
      (auth-session-user (:user result) :supabase))
    (let [user (create-local-user! email password)]
      (claim-legacy-local-expenses! (:id user))
      (auth-session-user user :local))))

(defn authenticate-user!
  [email password]
  (if (supabase-enabled?)
    (let [result (supabase-auth-request! (supabase-config)
                                         "/token"
                                         {"grant_type" "password"}
                                         {:email (normalize-email email)
                                          :password password})]
      (auth-session-user (:user result) :supabase))
    (if-let [user (authenticate-local-user email password)]
      (do
        (claim-legacy-local-expenses! (:id user))
        (auth-session-user user :local))
      (throw (ex-info "Invalid email or password." {:type :auth/invalid-credentials})))))

(defn current-user
  [request]
  (get-in request [:session :user]))

(defn local-auth-mode?
  []
  (not (supabase-enabled?)))

(defn auth-mode-label
  []
  (if (supabase-enabled?) "Supabase auth" "Local development auth"))

(defn current-user-id
  [request]
  (:id (current-user request)))

(defn require-auth
  [request]
  (when-not (current-user request)
    (response/redirect "/login")))

(defn read-expenses-supabase
  [user-id]
  (let [config (supabase-config)]
    (vec (or (supabase-request! config
                                "GET"
                                {"select" "*"
                                 "user_id" (str "eq." user-id)
                                 "order" "date.desc,id.desc"}
                                nil
                                {})
             []))))

(defn supabase-next-id
  []
  (let [config (supabase-config)
        rows (supabase-request! config
                                "GET"
                                {"select" "id"
                                 "order" "id.desc"
                                 "limit" "1"}
                                nil
                                {})]
    (inc (long (or (:id (first rows)) 0)))))

(defn read-expenses-local
  [user-id]
  (->> (read-all-expenses)
       (filter #(= (:user-id %) user-id))
       vec))

(defn read-expenses*
  [user-id]
  (if (supabase-enabled?)
    (read-expenses-supabase user-id)
    (read-expenses-local user-id)))

(defn next-id
  [expenses]
  (inc (reduce max 0 (map :id expenses))))

(defn create-expense!
  [user-id values]
  (let [expense (expense-from-params (if (supabase-enabled?)
                                       (supabase-next-id)
                                       (next-id (read-all-expenses)))
                                     user-id
                                     values)]
    (if (supabase-enabled?)
      (first (supabase-request! (supabase-config)
                                "POST"
                                {}
                                expense
                                {"Prefer" "return=representation"}))
      (do
        (write-expenses! (conj (read-all-expenses) expense))
        expense))))

(defn update-expense!
  [user-id expense-id values]
  (let [expense (expense-from-params expense-id user-id values)]
    (if (supabase-enabled?)
      (first (supabase-request! (supabase-config)
                                "PATCH"
                                {"id" (str "eq." expense-id)
                                 "user_id" (str "eq." user-id)}
                                expense
                                {"Prefer" "return=representation"}))
      (do
        (write-expenses! (update-expense-by-id (read-all-expenses) user-id expense-id expense))
        expense))))

(defn delete-expense!
  [user-id expense-id]
  (if (supabase-enabled?)
    (supabase-request! (supabase-config)
                       "DELETE"
                       {"id" (str "eq." expense-id)
                        "user_id" (str "eq." user-id)}
                       nil
                       {"Prefer" "return=minimal"})
    (write-expenses! (delete-expense-by-id (read-all-expenses) user-id expense-id))))

(defn parse-int
  [value]
  (try
    (Integer/parseInt (str value))
    (catch Exception _
      nil)))

(defn parse-amount
  [value]
  (try
    (Double/parseDouble (str value))
    (catch Exception _
      nil)))

(defn valid-date?
  [value]
  (try
    (LocalDate/parse value)
    true
    (catch DateTimeParseException _
      false)))

(defn valid-month?
  [value]
  (try
    (YearMonth/parse value)
    true
    (catch DateTimeParseException _
      false)))

(defn normalize-params
  [params]
  (letfn [(param [k]
            (or (get params k)
                (get params (name k))
                ""))]
    {:title (str/trim (param :title))
     :amount (str/trim (param :amount))
     :category (str/trim (param :category))
     :date (str/trim (param :date))}))

(defn normalize-auth-params
  [params]
  (letfn [(param [k]
            (or (get params k)
                (get params (name k))
                ""))]
    {:email (normalize-email (param :email))
     :password (str (param :password))}))

(defn validate-expense-input
  [{:keys [title amount category date]}]
  (let [parsed-amount (parse-amount amount)]
    (cond-> {}
      (str/blank? title) (assoc :title "Title is required.")
      (str/blank? category) (assoc :category "Category is required.")
      (str/blank? amount) (assoc :amount "Amount is required.")
      (and (not (str/blank? amount)) (nil? parsed-amount))
      (assoc :amount "Amount must be a valid number.")
      (and parsed-amount (<= parsed-amount 0))
      (assoc :amount "Amount must be greater than zero.")
      (str/blank? date) (assoc :date "Date is required.")
      (and (not (str/blank? date)) (not (valid-date? date)))
      (assoc :date "Date must be in YYYY-MM-DD format."))))

(defn validate-auth-input
  [{:keys [email password]} {:keys [enforce-password-strength?]}]
  (cond-> {}
    (str/blank? email) (assoc :email "Email is required.")
    (and (not (str/blank? email)) (not (re-matches #".+@.+\..+" email)))
    (assoc :email "Enter a valid email address.")
    (str/blank? password) (assoc :password "Password is required.")
    (and enforce-password-strength? (< (count password) 6))
    (assoc :password "Password must be at least 6 characters.")))

(defn expense-from-params
  [id user-id {:keys [title amount category date]}]
  {:id id
   :user-id user-id
   :title title
   :amount (double (parse-amount amount))
   :category category
   :date date})

(defn find-expense
  [expenses id]
  (first (filter #(= (:id %) id) expenses)))

(defn update-expense-by-id
  [expenses user-id id updated-expense]
  (mapv (fn [expense]
          (if (and (= (:id expense) id) (= (:user-id expense) user-id))
            updated-expense
            expense))
        expenses))

(defn delete-expense-by-id
  [expenses user-id id]
  (vec (remove #(and (= (:id %) id) (= (:user-id %) user-id)) expenses)))

(defn filter-expenses
  [expenses {:keys [category month]}]
  (->> expenses
       (filter (fn [{expense-category :category}]
                 (or (str/blank? category)
                     (= expense-category category))))
       (filter (fn [{expense-date :date}]
                 (or (str/blank? month)
                     (str/starts-with? expense-date month))))
       vec))

(defn filter-by-month
  [expenses month]
  (if (str/blank? month)
    expenses
    (filter-expenses expenses {:category "" :month month})))

(defn total-expenses
  [expenses]
  (reduce + 0.0 (map :amount expenses)))

(defn category-summary
  [expenses]
  (->> expenses
       (group-by :category)
       (map (fn [[category items]]
              {:category category
               :total (total-expenses items)}))
       (sort-by :category)
       vec))

(defn distinct-categories
  [expenses]
  (->> expenses
       (map :category)
       (remove str/blank?)
       distinct
       sort
       vec))

(defn money
  [amount]
  (format "%.2f" (double amount)))

(defn format-display-date
  [value]
  (try
    (.format (LocalDate/parse value) display-date-format)
    (catch Exception _
      value)))

(defn format-month-label
  [value]
  (if (valid-month? value)
    (let [year-month (YearMonth/parse value)
          month-name (.getDisplayName (.getMonth year-month) TextStyle/SHORT Locale/ENGLISH)]
      (str month-name " " (.getYear year-month)))
    "All months"))

(defn average-expense
  [expenses]
  (if (seq expenses)
    (/ (total-expenses expenses) (double (count expenses)))
    0.0))

(defn top-category
  [summary]
  (when (seq summary)
    (apply max-key :total summary)))

(defn dashboard-data
  [expenses filters]
  (let [filtered (filter-expenses expenses filters)
        summary (category-summary filtered)
        total (total-expenses filtered)
        selected-month-total (total-expenses (filter-by-month expenses (:month filters)))
        month-reference-total (if (str/blank? (:month filters)) 0.0 selected-month-total)]
    {:filtered-expenses filtered
     :summary summary
     :total total
     :categories (distinct-categories expenses)
     :average (average-expense filtered)
     :entry-count (count filtered)
     :top-category (top-category summary)
     :budget-progress (if (pos? monthly-budget)
                        (min 100.0 (* 100.0 (/ month-reference-total monthly-budget)))
                        0.0)
     :budget-warning? (and (not (str/blank? (:month filters)))
                           (> selected-month-total monthly-budget))
     :selected-month-total selected-month-total
     :filters filters}))

(defn trend-series
  [expenses]
  (let [daily-totals (->> expenses
                          (group-by :date)
                          (map (fn [[date items]]
                                 {:date date
                                  :total (total-expenses items)}))
                          (sort-by :date)
                          vec)
        recent-points (take-last 6 daily-totals)]
    {:labels (map #(format-display-date (:date %)) recent-points)
     :values (map :total recent-points)}))

(defn build-filter-url
  [filters overrides]
  (str "/?" (codec/form-encode (merge filters overrides))))

(defn layout
  [title & body]
  (page/html5
   [:head
    [:meta {:charset "utf-8"}]
    [:meta {:name "viewport" :content "width=device-width, initial-scale=1"}]
    [:title title]
    [:link {:rel "preconnect" :href "https://fonts.googleapis.com"}]
    [:link {:rel "preconnect" :href "https://fonts.gstatic.com" :crossorigin "anonymous"}]
    [:link {:rel "stylesheet"
            :href "https://fonts.googleapis.com/css2?family=DM+Sans:wght@400;500;700&family=Plus+Jakarta+Sans:wght@600;700;800&display=swap"}]
    [:link {:rel "stylesheet" :href "/styles.css"}]
    [:script {:src "https://cdn.jsdelivr.net/npm/chart.js"}]]
   [:body
    [:div.page-shell
     (into [:main.container] body)]]))

(defn nav-bar
  [expenses current-user]
  [:section.hero.dashboard-header
   [:div.hero-topbar
    [:div.hero-copy
     [:span.eyebrow "Expense intelligence"]
     [:div.hero-title-row
      [:div
       [:h1 "Expense Tracker"]
       [:p.subtitle "Track spending, add entries quickly, and keep your monthly budget in view."]]]
     [:div.hero-meta
      [:span.hero-chip (str (count expenses) " recorded expenses")]
      [:span.hero-chip "Monthly budget watch"]
      [:span.hero-chip (auth-mode-label)]
      (when current-user
        [:span.hero-chip.user-chip (:email current-user)])]]
    [:div.actions
     (when current-user
       [:a.button.button-secondary {:href "/"} "Dashboard"])
     (when current-user
       [:a.button {:href "/expenses/new"} "Add Expense"])
     (if current-user
       (form/form-to {:class "inline-form"} [:post "/logout"]
                     (form/submit-button {:class "button button-ghost"} "Log Out"))
       [:a.button {:href "/login"} "Sign In"])]]])

(defn error-block
  [errors]
  (when (seq errors)
    [:div.error-card
     [:h3 "Please fix the following"]
     [:ul.error-list
      (for [[_ message] errors]
        [:li {:key message} message])]]))

(defn auth-copy
  [mode]
  (if (= mode :register)
    "Create an account before tracking personal expenses. Each account gets its own expense history."
    "Sign in to view and manage your own expense history. Unauthenticated visitors cannot access the ledger."))

(defn auth-switch-copy
  [mode]
  (if (= mode :register)
    [:p.auth-switch-copy
     "Already have an account? "
     [:a.auth-switch-link {:href "/login"} "Sign in"]]
    [:p.auth-switch-copy
     "Need an account? "
     [:a.auth-switch-link {:href "/register"} "Create one"]]))

(defn auth-form
  [{:keys [mode action submit-label values errors global-error]}]
  [:section.auth-shell
   [:div.auth-brand
    [:a.auth-brand-mark {:href "/"}
     [:span.auth-brand-dot]
     [:span "Expense Tracker"]]
    [:p.auth-brand-copy
     (if (= mode :register)
       "Create an account to keep your expenses private."
       "Sign in to continue.")]]
   [:div.auth-panel
    [:div.section-intro
     [:span.section-kicker (if (= mode :register) "Create account" "Sign in")]
     [:h2 (if (= mode :register) "Create account" "Welcome back")]
     [:p.section-copy (auth-copy mode)]
     [:p.auth-mode-note
      (if (local-auth-mode?)
        "Local development mode"
        "Supabase authentication")]]
    (when global-error
      [:div.error-card
       [:h3 "Authentication failed"]
       [:ul.error-list
        [:li global-error]]])
    (error-block errors)
    (form/form-to [:post action]
                  [:div.form-grid.auth-form-grid
                   [:div.form-group
                    (form/label "email" "Email")
                    (form/text-field {:type "email"
                                      :placeholder "you@example.com"
                                      :autocomplete "email"} "email" (:email values ""))]
                   [:div.form-group
                    (form/label "password" "Password")
                    (form/password-field {:placeholder "At least 6 characters"
                                          :autocomplete (if (= mode :register) "new-password" "current-password")}
                                         "password")]]
                  [:div.form-actions
                   (form/submit-button {:class "button auth-submit"} submit-label)])
    (auth-switch-copy mode)]])

(defn expense-form
  [{:keys [action submit-label values errors categories heading]}]
  [:div.card.form-card.control-card
   [:div.section-intro
    [:span.section-kicker "Capture"]
    [:h2 heading]
    [:p.section-copy "Log a new expense in one step. Categories stay reusable as you build history."]]
   (error-block errors)
   (form/form-to [:post action]
                 [:div.form-grid
                  [:div.form-group
                   (form/label "title" "Title")
                   (form/text-field {:placeholder "Groceries"} "title" (:title values ""))]
                  [:div.form-group
                   (form/label "amount" "Amount")
                   (form/text-field {:type "number" :step "0.01" :min "0.01" :placeholder "250.00"} "amount" (:amount values ""))]
                  [:div.form-group
                   (form/label "category" "Category")
                   (form/text-field {:list "category-options" :placeholder "Food"} "category" (:category values ""))
                   [:datalist {:id "category-options"}
                    (for [category categories]
                      [:option {:key category :value category}])]]
                  [:div.form-group
                   (form/label "date" "Date")
                   (form/text-field {:type "date"} "date" (:date values ""))]]
                 [:div.form-actions
                  (form/submit-button {:class "button"} submit-label)
                  [:a.button.button-ghost {:href "/"} "Cancel"]])])

(defn filter-form
  [categories filters]
  [:div.card.control-card
   [:div.section-intro
    [:span.section-kicker "Refine"]
    [:h2 "Filters"]
    [:p.section-copy "Focus on one category or month without losing sight of the bigger picture."]]
   (form/form-to [:get "/"]
                 [:div.filter-grid
                  [:div.form-group
                   (form/label "category" "Category")
                   [:select {:name "category" :id "category"}
                    [:option {:value ""} "All categories"]
                    (for [category categories]
                      [:option {:key category
                                :value category
                                :selected (= category (:category filters))}
                       category])]]
                  [:div.form-group
                   (form/label "month" "Month")
                   (form/text-field {:type "month"
                                     :id "month"
                                     :name "month"
                                     :value (:month filters "")} "month")]
                  [:div.form-actions.inline-actions
                   (form/submit-button {:class "button"} "Apply Filters")
                   [:a.button.button-ghost {:href "/"} "Clear"]]])])

(defn trend-card
  [expenses {:keys [filters total]}]
  (let [{:keys [labels values]} (trend-series expenses)
        chart-data {:labels labels
                    :datasets [{:label "Spending trend"
                                :data values
                                :borderColor "#f15b6c"
                                :backgroundColor "rgba(241, 91, 108, 0.12)"
                                :tension 0.42
                                :fill true
                                :pointRadius 4
                                :pointHoverRadius 5
                                :pointBackgroundColor "#f45aa2"
                                :pointBorderWidth 0}]}]
    [:div.card.trend-card
     [:div.section-header
      [:div
       [:span.section-kicker "Overview"]
       [:h2 "Spending trend"]
       [:p.section-copy
        (if (str/blank? (:month filters))
          "Recent expense activity across your latest recorded dates."
          (str "Spending activity for " (format-month-label (:month filters)) "."))]]
      [:div.metric-inline
       [:span.metric-label "Visible spend"]
       [:strong.metric-inline-value (str "Rs. " (money total))]
       [:span.metric-inline-note
        (if (str/blank? (:month filters))
          "Across current results"
          (format-month-label (:month filters)))]]]
     (if (seq labels)
       [:div.trend-wrap
        [:canvas {:id "trendChart" :height "124"}]
        [:script
         (str "const expenseTrendData = " (json/write-str chart-data) ";"
              "const trendElement = document.getElementById('trendChart');"
              "if (trendElement) {"
              "new Chart(trendElement, {"
              "type: 'line',"
              "data: expenseTrendData,"
              "options: {responsive: true, maintainAspectRatio: false, plugins: {legend: {display: false}}, scales: {x: {grid: {display: false}, ticks: {color: '#8a7e99'}}, y: {beginAtZero: true, grid: {color: 'rgba(77,59,103,0.08)'}, ticks: {color: '#8a7e99'}}}}"
              "});"
              "}")] ]
       [:p.empty-state "Add more expenses to reveal a spending trend."])]))

(defn stat-card
  [kicker title value note class-name]
  [:div {:class (str "card insight-card " class-name)}
   [:span.section-kicker kicker]
   [:h2.insight-title title]
   [:strong.metric-value value]
   [:p.metric-note note]])

(defn budget-rail-card
  [{:keys [budget-progress budget-warning? filters selected-month-total]}]
  [:div.card.utility-card
   [:span.section-kicker "Budget"]
   [:h2.utility-title "Monthly progress"]
   [:p.section-copy
    (if (str/blank? (:month filters))
      "Select a month to compare spending against the monthly budget."
      (str "Tracking " (format-month-label (:month filters)) " against the fixed monthly budget."))]
   [:div.progress-block
    [:div.progress-copy
     [:span "Spent so far"]
     [:strong
      (if (str/blank? (:month filters))
        "Pick a month"
        (str "Rs. " (money selected-month-total) " / " (money monthly-budget)))]]
    [:div.progress-track
     [:span.progress-fill {:style (str "width: " budget-progress "%")}]]
    [:p.progress-note
     (if (str/blank? (:month filters))
       "No month selected."
       (if budget-warning?
         "Budget threshold exceeded."
         "Budget remains under control."))]]])

(defn quick-filters-card
  [categories filters]
  [:div.card.utility-card
   [:span.section-kicker "Shortcuts"]
   [:h2.utility-title "Quick filters"]
   [:p.section-copy "Jump to a category without opening the full filter form."]
   [:div.quick-filter-list
    [:a {:class (str "quick-filter-chip" (when (str/blank? (:category filters)) " is-active"))
         :href (build-filter-url filters {:category ""})}
     "All categories"]
    (for [category categories]
      [:a {:key category
           :class (str "quick-filter-chip" (when (= category (:category filters)) " is-active"))
           :href (build-filter-url filters {:category category})}
       category])]])

(defn utility-rail
  [categories filters data]
  [:aside.utility-rail
   (filter-form categories filters)
   (budget-rail-card data)
   (quick-filters-card categories filters)])

(defn insights-row
  [data]
  [:section.insights-row
   (stat-card "Average" "Average expense" (str "Rs. " (money (:average data)))
              "Useful for spotting spikes and unusual purchases."
              "insight-card-compact")
   (stat-card "Focus" "Top category"
              (if-let [top (:top-category data)] (:category top) "No data")
              (if-let [top (:top-category data)]
                (str "Rs. " (money (:total top)) " spent in the largest category.")
                "Add a few expenses to surface category leaders.")
              "insight-card-compact")
   (stat-card "Count" "Entries" (str (:entry-count data))
              "Visible transactions in the current view."
              "insight-card-compact")])

(defn category-summary-table
  [summary]
  [:div.card.breakdown-card
   [:div.section-intro
    [:span.section-kicker "Composition"]
    [:h2 "Category Summary"]
    [:p.section-copy "A quick ranking of where the money is going."]]
   (if (seq summary)
     (let [overall-total (reduce + 0.0 (map :total summary))]
       [:div.category-stack
        (for [{:keys [category total]} summary]
          (let [share (if (pos? overall-total)
                        (* 100.0 (/ total overall-total))
                        0.0)]
            [:div.category-row {:key category}
             [:div.category-row-top
              [:div.category-name-group
               [:span.category-dot]
               [:span.category-name category]]
              [:strong.category-amount (str "Rs. " (money total))]]
             [:div.category-track
              [:span.category-fill {:style (str "width: " share "%")}]]
             [:span.category-share (str (format "%.0f" share) "% of spend")]]))])
     [:p.empty-state "No category data available for the selected filters."])])

(defn expenses-table
  [expenses]
  [:div.card.table-card
   [:div.section-header
    [:div
     [:span.section-kicker "Ledger"]
     [:h2 "Expenses"]
     [:p.section-copy "Recent transactions, grouped into a cleaner list for quick scanning and editing."]]
    [:a.button {:href "/expenses/new"} "Add Expense"]]
   (if (seq expenses)
     [:div.table-wrap
      [:table.expense-table
       [:thead
        [:tr
         [:th "Title"]
         [:th "Amount"]
         [:th "Category"]
         [:th "Date"]
         [:th "Actions"]]]
       [:tbody
        (for [{:keys [id title amount category date]} expenses]
          [:tr {:key id}
           [:td
            [:div.table-title title]
            [:div.table-subtitle (str "Recorded on " (format-display-date date))]]
           [:td.table-amount (str "Rs. " (money amount))]
           [:td
            [:span.category-pill category]]
           [:td (format-display-date date)]
           [:td.actions-cell
            [:a.link-button {:href (str "/expenses/" id "/edit")} "Edit"]
            (form/form-to {:class "inline-form"} [:post (str "/expenses/" id "/delete")]
                          (form/submit-button {:class "link-button danger-button"
                                               :onclick "return confirm('Delete this expense?');"}
                                              "Delete"))]])]]]
     [:p.empty-state "No expenses found for the selected filters."])])

(defn chart-card
  [summary]
  (let [labels (map :category summary)
        totals (map :total summary)
        chart-data {:labels labels
                    :datasets [{:label "Expenses by Category"
                                :data totals
                                :backgroundColor ["#ff8a63" "#f45aa2" "#8c52ff" "#ffb36b" "#ff5f6d" "#ff7f50" "#c65cff"]
                                :borderWidth 0
                                :hoverOffset 8}]}]
    [:div.card.chart-card
     [:div.section-intro
      [:span.section-kicker "Visual"]
      [:h2 "Spending mix"]
      [:p.section-copy "A compact doughnut chart for category balance at a glance."]]
     (if (seq summary)
       [:div.chart-wrap
        [:canvas {:id "categoryChart" :height "120"}]
        [:script
         (str "const expenseChartData = " (json/write-str chart-data) ";"
              "const chartElement = document.getElementById('categoryChart');"
              "if (chartElement) {"
              "new Chart(chartElement, {"
              "type: 'doughnut',"
              "data: expenseChartData,"
              "options: {responsive: true, cutout: '68%', plugins: {legend: {position: 'bottom', labels: {usePointStyle: true, boxWidth: 10, padding: 18}}}}"
              "});"
              "}")] ]
       [:p.empty-state "Add expenses to see the category distribution chart."])]))

(defn dashboard-page
  [expenses filters add-form current-user]
  (let [{:keys [filtered-expenses summary categories] :as data}
        (dashboard-data expenses filters)]
    (layout
     "Expense Tracker"
     (nav-bar expenses current-user)
     [:section.dashboard-shell
      [:div.dashboard-main
       [:section.analytics-mosaic
        (trend-card filtered-expenses data)
        (chart-card summary)]
       (insights-row data)
       [:section.dashboard-section
        (expense-form (merge {:action "/expenses"
                              :submit-label "Save Expense"
                              :values {:date (str (LocalDate/now))}
                              :errors {}
                              :heading "Quick Add Expense"}
                             add-form
                             {:categories categories}))]
       [:section.dashboard-section
        (category-summary-table summary)]]
      (utility-rail categories filters data)]
     (expenses-table filtered-expenses))))

(defn form-page
  [{:keys [title heading action submit-label values errors categories current-user]}]
  (layout
   title
   (nav-bar [] current-user)
   (expense-form {:action action
                  :submit-label submit-label
                  :values values
                  :errors errors
                  :categories categories
                  :heading heading})))

(defn auth-page
  [{:keys [title mode action submit-label values errors global-error]}]
  (page/html5
   [:head
    [:meta {:charset "utf-8"}]
    [:meta {:name "viewport" :content "width=device-width, initial-scale=1"}]
    [:title title]
    [:link {:rel "preconnect" :href "https://fonts.googleapis.com"}]
    [:link {:rel "preconnect" :href "https://fonts.gstatic.com" :crossorigin "anonymous"}]
    [:link {:rel "stylesheet"
            :href "https://fonts.googleapis.com/css2?family=DM+Sans:wght@400;500;700&family=Plus+Jakarta+Sans:wght@600;700;800&display=swap"}]
    [:link {:rel "stylesheet" :href "/styles.css"}]]
   [:body.auth-page-body
    [:main.auth-page-main
     (auth-form {:mode mode
                 :action action
                 :submit-label submit-label
                 :values values
                 :errors errors
                 :global-error global-error})]]))

(defn html-response
  [body]
  (-> (response/response body)
      (response/content-type "text/html; charset=utf-8")))

(defn supabase-user-scope-missing?
  [ex]
  (let [message (or (.getMessage ex) "")
        body (or (:body (ex-data ex)) "")]
    (or (str/includes? message "column expenses.user_id does not exist")
        (str/includes? body "column expenses.user_id does not exist"))))

(defn setup-error-page
  []
  (-> (html-response
       (layout
        "Setup Required"
        [:section.auth-shell
         [:div.auth-brand
          [:span.auth-brand-mark
           [:span.auth-brand-dot]
           [:span "Expense Tracker"]]
          [:p.auth-brand-copy "Your Supabase project is missing the new user-scoped expense column."]]
         [:div.auth-panel
          [:div.section-intro
           [:span.section-kicker "Setup required"]
           [:h2 "Run the expense user-scope migration"]
           [:p.section-copy "Authentication succeeded, but the `expenses` table has not been updated yet."]
           [:p.auth-mode-note "Apply the migration below, then refresh the app."]]
          [:div.error-card
           [:h3 "Required migration"]
           [:ul.error-list
            [:li "Run `supabase db push` if this project is connected to your Supabase environment."]
            [:li "Or apply `supabase/migrations/20260326102000_add_expense_user_scope.sql` manually in the SQL editor."]]]]]))
      (response/status 500)))

(defn wrap-friendly-errors
  [handler]
  (fn [request]
    (try
      (handler request)
      (catch clojure.lang.ExceptionInfo ex
        (if (supabase-user-scope-missing? ex)
          (setup-error-page)
          (throw ex))))))

(defn redirect-home
  []
  (response/redirect "/"))

(defn login-page-response
  [params]
  (html-response
   (auth-page (merge {:title "Sign In"
                      :mode :login
                      :action "/login"
                      :submit-label "Sign In"
                      :values {}
                      :errors {}}
                     params))))

(defn register-page-response
  [params]
  (html-response
   (auth-page (merge {:title "Create Account"
                      :mode :register
                      :action "/register"
                      :submit-label "Create Account"
                      :values {}
                      :errors {}}
                     params))))

(defn dashboard-handler
  [request]
  (if-let [auth-response (require-auth request)]
    auth-response
    (let [params (:params request)
          category (str/trim (or (get params :category) (get params "category") ""))
          month (str/trim (or (get params :month) (get params "month") ""))
          filters {:category category
                   :month (if (valid-month? month) month "")}
          user (current-user request)]
      (html-response (dashboard-page (read-expenses* (:id user)) filters {} user)))))

(defn new-expense-handler
  [request]
  (if-let [auth-response (require-auth request)]
    auth-response
    (let [user (current-user request)
          expenses (read-expenses* (:id user))]
      (html-response
       (form-page {:title "Add Expense"
                   :heading "Add Expense"
                   :action "/expenses"
                   :submit-label "Create Expense"
                   :values {:date (str (LocalDate/now))}
                   :errors {}
                   :categories (distinct-categories expenses)
                   :current-user user})))))

(defn create-expense-handler
  [request]
  (if-let [auth-response (require-auth request)]
    auth-response
    (let [user (current-user request)
          expenses (read-expenses* (:id user))
          values (normalize-params (:params request))
          errors (validate-expense-input values)]
      (if (seq errors)
        (html-response
         (dashboard-page expenses
                         {:category "" :month ""}
                         {:values values
                          :errors errors}
                         user))
        (do
          (create-expense! (:id user) values)
          (redirect-home))))))

(defn edit-expense-handler
  [id request]
  (if-let [auth-response (require-auth request)]
    auth-response
    (let [expense-id (parse-int id)
          user (current-user request)
          expenses (read-expenses* (:id user))
          expense (find-expense expenses expense-id)]
      (if expense
        (html-response
         (form-page {:title "Edit Expense"
                     :heading "Edit Expense"
                     :action (str "/expenses/" expense-id "/update")
                     :submit-label "Update Expense"
                     :values (update expense :amount money)
                     :errors {}
                     :categories (distinct-categories expenses)
                     :current-user user}))
        (-> (html-response (layout "Not Found" [:div.container [:div.card.panel [:p.empty-state "Expense not found."]]]))
            (response/status 404))))))

(defn update-expense-handler
  [id request]
  (if-let [auth-response (require-auth request)]
    auth-response
    (let [expense-id (parse-int id)
          user (current-user request)
          expenses (read-expenses* (:id user))
          existing-expense (find-expense expenses expense-id)
          values (normalize-params (:params request))
          errors (validate-expense-input values)]
      (cond
        (nil? existing-expense)
        (-> (response/response (layout "Not Found" [:div.container [:div.card.panel [:p.empty-state "Expense not found."]]]))
            (response/content-type "text/html; charset=utf-8")
            (response/status 404))

        (seq errors)
        (html-response
         (form-page {:title "Edit Expense"
                     :heading "Edit Expense"
                     :action (str "/expenses/" expense-id "/update")
                     :submit-label "Update Expense"
                     :values values
                     :errors errors
                     :categories (distinct-categories expenses)
                     :current-user user}))

        :else
        (do
          (update-expense! (:id user) expense-id values)
          (redirect-home))))))

(defn delete-expense-handler
  [id request]
  (if-let [auth-response (require-auth request)]
    auth-response
    (let [expense-id (parse-int id)]
      (delete-expense! (current-user-id request) expense-id)
      (redirect-home))))

(defn login-page-handler
  [request]
  (if (current-user request)
    (redirect-home)
    (login-page-response {})))

(defn register-page-handler
  [request]
  (if (current-user request)
    (redirect-home)
    (register-page-response {})))

(defn login-handler
  [request]
  (let [values (normalize-auth-params (:params request))
        errors (validate-auth-input values {:enforce-password-strength? false})]
    (if (seq errors)
      (login-page-response {:values values :errors errors})
      (try
        (assoc (redirect-home) :session {:user (authenticate-user! (:email values) (:password values))})
        (catch Exception ex
          (login-page-response {:values (dissoc values :password)
                                :global-error (.getMessage ex)}))))))

(defn register-handler
  [request]
  (let [values (normalize-auth-params (:params request))
        errors (validate-auth-input values {:enforce-password-strength? true})]
    (if (seq errors)
      (register-page-response {:values values :errors errors})
      (try
        (assoc (redirect-home) :session {:user (register-user! (:email values) (:password values))})
        (catch Exception ex
          (register-page-response {:values (dissoc values :password)
                                   :global-error (.getMessage ex)}))))))

(defn logout-handler
  []
  (assoc (response/redirect "/login") :session {}))

(defroutes app-routes
  (GET "/" request (dashboard-handler request))
  (GET "/login" request (login-page-handler request))
  (GET "/register" request (register-page-handler request))
  (POST "/login" request (login-handler request))
  (POST "/register" request (register-handler request))
  (POST "/logout" [] (logout-handler))
  (GET "/expenses/new" request (new-expense-handler request))
  (POST "/expenses" request (create-expense-handler request))
  (GET "/expenses/:id/edit" [id :as request] (edit-expense-handler id request))
  (POST "/expenses/:id/update" [id :as request] (update-expense-handler id request))
  (POST "/expenses/:id/delete" [id :as request] (delete-expense-handler id request))
  (route/resources "/")
  (route/not-found
   (-> (html-response
        (layout "Not Found"
                [:div.container [:div.card.panel [:p.empty-state "The requested page could not be found."]]]))
       (response/status 404))))

(def app
  (wrap-friendly-errors
   (wrap-defaults
    app-routes
    (-> site-defaults
        (assoc-in [:security :anti-forgery] false)
        (assoc-in [:session :cookie-attrs] {:http-only true
                                            :same-site :lax})))))

(defn -main
  [& _]
  (when-not (supabase-enabled?)
    (ensure-edn-file! data-file "[]")
    (ensure-edn-file! users-file "[]"))
  (println "Starting Expense Tracker on http://localhost:3000")
  (run-jetty #'app {:port 3000 :join? false}))
