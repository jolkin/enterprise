(require "asdf")
(asdf:load-system "mtk-mcclim-dot")

(let ((cl-dot:*dot-path* "dot"))
  (asdf:test-system "mtk-mcclim-dot"))
