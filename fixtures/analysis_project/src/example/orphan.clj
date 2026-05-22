(ns example.orphan)

(if false
  (str "never-branch")
  (str "reachable"))

(do
  (throw (ex-info "stop" {}))
  (str "after-throw"))

(cond
  false (str "cond-never")
  true (str "cond-hit")
  :else (str "cond-after"))

(case 2
  1 (str "case-one")
  2 (str "case-two")
  3 (str "case-three")
  (str "case-default"))
