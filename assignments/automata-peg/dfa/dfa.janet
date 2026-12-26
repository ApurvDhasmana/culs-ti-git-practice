# Task 1: deterministic finite automata.
# Self-check from assignments/automata-peg: janet dfa/test.janet
#
# Choose your own representation of a DFA. The tests only call the three
# functions below and read the four example automata by name.
(defn contains-value?
  "Returns true if a collection contains the given value."
  [items value]
  (var found false)
  (each item items
    (if (= item value)
      (set found true)))
  found)


(defn accepts?
  "True when dfa accepts input, false otherwise."
  [dfa input]
  (var state (get dfa :start))
  (var valid true)

  (each byte input
    (if valid
      (if (contains-value? (get dfa :alphabet) byte)
        (do
          (set state (get (get (get dfa :transitions) state) byte))
          (if (= state nil)
            (set valid false)))
        (set valid false))))

  (if valid
    (contains-value? (get dfa :accepting) state)
    false))


(defn complete?
  "True when dfa has a transition for every state and every alphabet symbol."
  [dfa]
  (var result true)

  (each state (get dfa :states)
    (each symbol (get dfa :alphabet)
      (if (= nil (get (get (get dfa :transitions) state) symbol))
        (set result false))))

  result)

(defn state-count
  "The number of states of dfa."
  [dfa]
  (length (get dfa :states)))

# Even number of `a`s, over {a, b}. Minimal and complete.
(def even-as
  @{
    :states [:even :odd]
    :alphabet [97 98]
    :start :even
    :accepting [:even]
    :transitions @{
      :even @{97 :odd 98 :even}
      :odd  @{97 :even 98 :odd}
    }
  })

# Binary numbers divisible by 3, over {0, 1}. Minimal and complete.
(def div-by-3
  @{
    :states [:r0 :r1 :r2]
    :alphabet [48 49]
    :start :r0
    :accepting [:r0]
    :transitions @{
      :r0 @{48 :r0 49 :r1}
      :r1 @{48 :r2 49 :r0}
      :r2 @{48 :r1 49 :r2}
    }
  })

# Words that end with `ab`, over {a, b}. Minimal and complete.
(def ends-with-ab
  @{
    :states [:start :seen-a :seen-ab]
    :alphabet [97 98]
    :start :start
    :accepting [:seen-ab]
    :transitions @{
      :start   @{97 :seen-a 98 :start}
      :seen-a  @{97 :seen-a 98 :seen-ab}
      :seen-ab @{97 :seen-a 98 :start}
    }
  })

# Exactly the word `ab`, over {a, b}, with no dead state, so incomplete.
(def exactly-ab
  @{
    :states [:start :seen-a :seen-ab]
    :alphabet [97 98]
    :start :start
    :accepting [:seen-ab]
    :transitions @{
      :start  @{97 :seen-a}
      :seen-a @{98 :seen-ab}
    }
  })
