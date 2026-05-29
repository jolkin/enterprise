(uiop:define-package #:opsat-v3/search/all
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/search/a-star
          #:opsat-v3/search/bb
          #:opsat-v3/search/defs
          #:opsat-v3/search/depth-first
          #:opsat-v3/search/utils)
  (:reexport #:opsat-v3/search/defs)
  (:export #:make-branch-and-bound-searcher
           #:make-depth-first-searcher
           #:make-a-star-searcher))

(in-package #:opsat-v3/search/all)

(defsection @opsat-v3/search (:title "OPSAT-V3 Search methods"
                              :export-children t)
  "This section describes the various search methods that opsat supports and
their options."
  (@opsat-v3/search/a-star section)
  (@opsat-v3/search/bb section)
  (@opsat-v3/search/depth-first section))

(defsection @opsat-v3-dev/search (:title "OPSAT-V3 Search methods")
  "This section describes the various search methods that opsat supports."
  (@opsat-v3-dev/search/defs section)
  (@opsat-v3-dev/search/utils section)
  (@opsat-v3-dev/search/depth-first section)
  (@opsat-v3-dev/search/bb section)
  (@opsat-v3-dev/search/a-star section))
