(uiop:define-package #:opsat-v3/search/tree
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/log))

(in-package #:opsat-v3/search/tree)

(setup-logger)

(defsection @opsat-v3-dev/search/tree (:title "tree searches")
  "tree searches!"
  (search-tree structure)
  (make-search-tree function)
  (search-tree/last-id structure-accessor)
  (search-tree/queue structure-accessor)

  (search-node structure)
  (make-search-node function)
  (search-node/id structure-accessor)
  (search-node/item structure-accessor)
  (search-node/parent structure-accessor)
  (search-node/finalp structure-accessor))

(defstruct (search-tree (:conc-name search-tree/))
  (last-id 0 :type (integer 0))
  queue)

(defstruct (search-node (:conc-name search-node/))
  (id 0
      :type (integer 0)
      :read-only t)
  item
  (parent 0 :type (integer 0) :read-only t)
  (finalp nil
          :type boolean))
