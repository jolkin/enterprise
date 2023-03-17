;; These lines are needed for `num-opt` to load the solver backends.
;; Typically, they would be in one's Lisp startup script, signaling to
;; the CFFI that Ipopt and CPLEX are installed and accessible on the
;; host system. For CI, this host is our Docker development image, which
;; includes these solvers, but relies on the user mounting in their Lisp
;; startup script(s).  Rather than customize the default CI's Lisp
;; startup, we defer "announcing" these features to Lisp until just
;; before they're needed to load Rubato's dependencies, in preparation
;; to run the tests.
(pushnew :ipopt *features*)
(pushnew :cplex *features*)

;; This is the actual test script.
(require "asdf")
(asdf:test-system "rubato")
