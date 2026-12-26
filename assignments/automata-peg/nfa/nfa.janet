# Task 2: from NFA to DFA.
# Self-check from assignments/automata-peg: janet nfa/test.janet
# Bonus self-check: janet nfa/test-epsilon.janet
#
# Choose your own representation of an NFA. `nfa->dfa` returns a DFA in
# your own task 1 representation, so it runs on the functions imported here.

(import ../dfa/dfa)
(defn- targets
  "Returns states reachable from a state using one symbol."
  [nfa state symbol]
  (get (get (get nfa :transitions) state) symbol @[]))

(defn- epsilon-closure
  "Returns all states reachable through epsilon transitions."
  [nfa states]
  (def seen @{})
  (def stack (array/slice states))

  (while (> (length stack) 0)
    (def s (array/pop stack))
    (unless (get seen s)
      (put seen s true)
      (each t (targets nfa s :epsilon)
        (array/push stack t))))

  (sorted (keys seen)))

(defn- move
  "Returns states reachable by reading a symbol, including epsilon moves."
  [nfa states symbol]
  (def out @{})

  (each s states
    (each t (targets nfa s symbol)
      (put out t true)))

  (epsilon-closure nfa (keys out)))

(defn- any-accepting?
  "Returns true if any current state is accepting."
  [nfa states]
  (var found false)

  (each s states
    (if (dfa/contains-value? (get nfa :accepting) s)
      (set found true)))

  found)

(defn- subset-name
  "Creates a unique name for a set of NFA states."
  [states]
  (keyword "{" (string/join (map string states) ",") "}"))

(defn nfa-accepts?
  "True when nfa accepts the input string. Tracks all states the NFA can be in."
  [nfa input]
  (var current (epsilon-closure nfa [(get nfa :start)]))
  (var valid true)

  (each byte input
    (if valid
      (if (dfa/contains-value? (get nfa :alphabet) byte)
        (set current (move nfa current byte))
        (set valid false))))

  (if valid
    (any-accepting? nfa current)
    false))

(defn nfa->dfa
  "Builds a DFA using subset construction."
  [nfa]
  (def alphabet (get nfa :alphabet))
  (def start-set (epsilon-closure nfa [(get nfa :start)]))
  (def start-name (subset-name start-set))
  (def subsets @{start-name start-set})
  (def order @[start-name])
  (def transitions @{})

  (var i 0)
  (while (< i (length order))
    (def name (get order i))
    (def subset (get subsets name))
    (def row @{})

    (each symbol alphabet
      (def target (move nfa subset symbol))
      (def target-name (subset-name target))

      (unless (get subsets target-name)
        (put subsets target-name target)
        (array/push order target-name))

      (put row symbol target-name))

    (put transitions name row)
    (++ i))

  (def accepting @[])
  (each name order
    (if (any-accepting? nfa (get subsets name))
      (array/push accepting name)))

   @{
    :states (tuple/slice order)
    :alphabet alphabet
    :start start-name
    :accepting (tuple/slice accepting)
    :transitions transitions
  })

# Words whose third symbol from the end is `a`, over {a, b}.
(def third-from-end-a
  @{
    :states [:q0 :q1 :q2 :q3]
    :alphabet [97 98]
    :start :q0
    :accepting [:q3]
    :transitions @{
      :q0 @{97 [:q0 :q1] 98 [:q0]}
      :q1 @{97 [:q2] 98 [:q2]}
      :q2 @{97 [:q3] 98 [:q3]}
    }
  })

# Words that end with `ab`, over {a, b}.
(def ends-with-ab-nfa
  @{
    :states [:q0 :q1 :q2]
    :alphabet [97 98]
    :start :q0
    :accepting [:q2]
    :transitions @{
      :q0 @{97 [:q0 :q1] 98 [:q0]}
      :q1 @{98 [:q2]}
    }
  })


# Bonus: ε-NFAs for a*b* and for a+ | b+, over {a, b}.

# Accepts zero or more a's followed by zero or more b's.
(def a-star-b-star
  @{
    :states [:s :t]
    :alphabet [97 98]
    :start :s
    :accepting [:t]
    :transitions @{
      :s @{97 [:s] :epsilon [:t]}
      :t @{98 [:t]}
    }
  })

# Accepts one or more a's OR one or more b's.
(def a-plus-or-b-plus
  @{
    :states [:s :a0 :a1 :b0 :b1]
    :alphabet [97 98]
    :start :s
    :accepting [:a1 :b1]
    :transitions @{
      :s  @{:epsilon [:a0 :b0]}
      :a0 @{97 [:a1]}
      :a1 @{97 [:a1]}
      :b0 @{98 [:b1]}
      :b1 @{98 [:b1]}
    }
  })