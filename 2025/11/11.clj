#!/usr/bin/env -S clojure -M

; AoC 2025 Day 11

(require
 '[clojure.java.io]
 '[clojure.core.match :refer [match]])

(defn parse-line [line]
  (let [[k & elems] (->> (re-seq #"\w+" line) 
                        (map keyword))]
    [k elems]))

(defn parse-file [path] 
  (with-open [rdr (clojure.java.io/reader path)] 
    (->> 
     (line-seq rdr)
     (reduce (fn [m line] 
               (let [[k elems] (parse-line line)]
                 (assoc m k elems)))
             {}))))

; BFS to find all paths from :you to :out, without any memoisation - we need to visit all nodes
(defn find-solutions1 [input]
  (loop [frontier (conj clojure.lang.PersistentQueue/EMPTY :you)
         found 0]
    (if (seq frontier)
      (let [node (peek frontier)
            frontier'   (pop frontier)]
        (if (= :out node) 
          (recur frontier' (inc found))
          (let [nexts (node input)]
            (recur (into frontier' nexts)
                   found))))
      found)))

; DFS+memoisation to find all paths from :svr to :out, while tracking whether we have seen :fft or :dac on the way
(defn find-solutions2 [input]
  (let [cell (atom nil)
        count-paths
        (memoize
         (fn [node flags]
           (match [node flags]
             [:out #{:fft :dac}] 1
             [:out _] 0
             :else (let [flags' (cond-> flags (#{:fft :dac} node) (conj node))] (->>
                                                                                 (node input)
                                                                                 (map #(@cell % flags'))
                                                                                 (reduce +))))))]
    ; hack: in order for memoize to work, we capture a cell in the closure. The recursion will call the
    ; cell, which contains the shim returned by memoize. Here we set the cell so that the function now can call itself
    (reset! cell count-paths)
    (count-paths :svr #{})))

(defn part1 [input]
  (println "part 1:" (find-solutions1 input)))

(defn part2 [input]
  (println "part 2:" (find-solutions2 input)))

(def script-name (.getName (java.io.File. *file*)))

(defn -main [& args]
  (when (not= 1 (count args))
    (binding [*out* *err*]
      (printf "usage: %s <input-file>%n" script-name)
      (flush))
    (System/exit 2))
  (let [input (parse-file (first args))]
    (part1 input)
    (part2 input)))

(apply -main *command-line-args*)

(comment
  (parse-file "ex")
  (parse-file "input")
  (find-solutions1 (parse-file "ex"))
  (find-solutions2 (parse-file "ex2"))
  (find-solutions1 (parse-file "input"))
  (find-solutions2 (parse-file "input"))
  )
