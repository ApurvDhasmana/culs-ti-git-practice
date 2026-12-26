# Task 3: a command language parsed with a PEG.
# Self-check: janet peg/test.janet

(def grammar
  (peg/compile
    ~{
      # ---------- Basic rules ----------
      :S (some " ")
      :_ (any " ")
      :e (if (+ " " -1) "")

      # ---------- Tags ----------
      :tag (* "#" (<- (some (+ (range "az" "09") "-"))) :e)
      :tags (* (constant :tags)
               (group (any (* :S :tag))))

      # ---------- Titles ----------
      # Escaped quotes and backslashes.
      :escape (+ (* "\\\"" (constant "\""))
                 (* "\\\\" (constant "\\")))

      :qchar (+ :escape (<- (if-not (set "\"\\") 1)))

      # A quoted title must contain at least one character.
      :quoted (* "\"" (% (some :qchar)) "\"" :e)

      # Keywords terminate a bare title.
      :keyword (* (+ "due" "at" "for") :e)

      :word (* (not "#")
               (not :keyword)
               (some (if-not (set " \"") 1)))

      :bare (<- (* :word (any (* :S :word))))

      :title (* (constant :title) (+ :quoted :bare))

      # ---------- Dates ----------
      :month (+ (* "0" (range "19"))
                (* "1" (range "02")))

      :day (+ (* "0" (range "19"))
              (* (range "12") (range "09"))
              (* "3" (range "01")))

      :date (* (constant :date)
               (/ (* (constant :year) (number (4 (range "09"))) "-"
                     (constant :month) (number :month) "-"
                     (constant :day) (number :day))
                  ,struct)
               :e)

      # ---------- Times ----------
      :hour (+ (* (range "01") (range "09"))
               (* "2" (range "03")))

      :minute (* (range "05") (range "09"))

      :time (* (constant :time)
               (/ (* (constant :hour) (number :hour) ":"
                     (constant :minute) (number :minute))
                  ,struct)
               :e)

      :at-time (* :S "at" :S :time)

      # ---------- Durations ----------
      :int (number (some (range "09")))

      # Try the combined format before the shorter formats.
      :duration (* (constant :duration)
                   (+ (/ (* :int "h" :int "m")
                         ,(fn [h m] (+ (* 60 h) m)))
                      (/ (* :int "h")
                         ,(fn [h] (* 60 h)))
                      (/ (* :int "m")
                         ,(fn [m] m)))
                   :e)

      # ---------- IDs ----------
      :id (* (constant :id)
             (number (* (range "19") (any (range "09"))))
             :e)

      # ---------- Add command ----------
      :add (* (constant :command)
              (constant :add)
              "add" :S
              :title
              :tags
              (? (* :S "due" :S :date (? :at-time)))
              (? (* :S "for" :S :duration)))

      # ---------- Start command ----------
      :start (* (constant :command)
                (constant :start)
                "start" :S
                :title
                :tags
                (? :at-time))

      # ---------- Stop command ----------
      :stop (* (constant :command)
               (constant :stop)
               "stop" :e
               (? :at-time))

      # ---------- Done command ----------
      :done (* (constant :command)
               (constant :done)
               "done" :S
               :id)

      # ---------- List command ----------
      :range (* (constant :range)
                (+ (* "today" (constant :today))
                   (* "week" (constant :week))
                   (* "all" (constant :all)))
                :e)

      :list (* (constant :command)
               (constant :list)
               "list" :e
               (? (* :S :range))
               :tags)

      # ---------- Main rule ----------
      # Construct one dictionary and require the entire line to match.
      :main (* :_
               (/ (+ :add :start :stop :done :list) ,struct)
               :_
               -1)
    }))

(defn parse
  "The command `line` as a dictionary, or nil when it is not a command."
  [line]
  (first (peg/match grammar line)))