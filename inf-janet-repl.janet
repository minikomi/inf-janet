# The stock REPL owns parsing, compilation, and the persistent environment.
# Customize the display of successful evaluations at its on-status hook.
(defn- display-value [value]
  (cond
    (and (string? value) (string/find "\n" value))
    (print "\x1b[35m" value "\x1b[0m")

    # Janet's pretty printer keeps dictionaries with fewer than four keys
    # inline, even when their values are long PEG expressions.
    (and (dictionary? value) (<= 2 (length value) 3)
         (not (if (table? value) (table/getproto value) (struct/getproto value))))
    (do
      (print (if (table? value) "@{" "{"))
      (each key (sort (keys value))
        (printf "  %.20P %.20P" key (get value key)))
      (print "}"))

    (printf "%.20P" value)))

(defn run [env]
  (def report-status (debugger-on-status env 1 true))
  (var compact false)

  (defn read-chunk [buf parser]
    (def delimiters (parser/state parser :delimiters))
    (def prompt (if-let [prompt-fn (env *repl-prompt*)]
                  (prompt-fn parser)
                  (string "repl:" ((parser/where parser) 0) ":" delimiters "> ")))
    (prin prompt)
    (flush)
    (when (empty? delimiters) (set compact false))
    (def input (file/read stdin :line buf))
    # Emacs's programmatic eval functions parse the stock one-line response.
    (if (and input (empty? delimiters) (= (string input) "# inf-janet compact\n"))
      (do (set compact true) (file/read stdin :line (buffer/clear buf)))
      input))

  (defn on-status [fiber value]
    (if (and (= :dead (fiber/status fiber)) (not compact))
      (do
        (put env '_ @{:value value})
        (print)
        (display-value value)
        (flush))
      (report-status fiber value)))

  (repl read-chunk on-status env))

(defn main [&]
  (def env (make-env))
  (put env *pretty-format* "%.20q")
  (when-let [profile (dyn *profilepath*)]
    (dofile profile :exit true :env env)
    (put env *current-file* nil))
  (run env))
