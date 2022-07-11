;;;; Copyright (c) 2009 Massachusetts Institute of Technology

;;;; This software may not be redistributed, and can only be retained and used
;;;; with the explicit written consent of the author, subject to the following
;;;; conditions:

;;;; The above copyright notice and this permission notice shall be included in
;;;; all copies or substantial portions of the Software.

;;;; This software may only be used for non-commercial, non-profit, research
;;;; activities.

;;;; THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESSED
;;;; OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
;;;; FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL
;;;; THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
;;;; LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING
;;;; FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER
;;;; DEALINGS IN THE SOFTWARE.

;;;; Authors:
;;;;   David C. Wang


(defsystem #:abstract-data-types
  :name "abstract-data-types"
  :version (:read-file-form "abstract-data-types/version.lisp-expr")
  :description "MERS Toolkit: Abstract Data Types"
  :author "David Wang"
  :maintainer "MIT MERS Group"
  :pathname "abstract-data-types/"
  :components ((:module "naming-utils"
                :components  ((:file "package")
                              (:file "naming-utils"
                               :depends-on ("package"))))
               (:module "clos-utils"
                :components ((:file "package")
                             (:file "errors"
                              :depends-on ("package"))
                             (:file "parse-lambda-list"
                              :depends-on ("package"))
                             (:file "clos-utils"
                              :depends-on ("package"))
                             (:file "inheritance-doc"
                              :depends-on ("package"))
                             (:file "interface"
                              :depends-on ("package" "errors" "clos-utils"))
                             (:file "checks"
                              :depends-on ("package" "errors" "interface" "clos-utils"))
                             (:file "test-clos-utils"
                              :depends-on ("package" "interface" "checks"))))

               (:file "package" :depends-on ("clos-utils" "naming-utils"))

               (:module "comparators"
                :components ((:file "comparator")
                             (:file "general-comparator" :depends-on ("comparator"))
                             (:file "keyed-comparator" :depends-on ("comparator"))
                             (:file "min-comparator" :depends-on ("comparator"))
                             (:file "max-comparator" :depends-on ("comparator")))
                :depends-on ("package"))

               ;;; INTERFACES
               (:file "interfaces/collection"
                :depends-on ("package"))
               (:file "interfaces/list"
                :depends-on ("package" "interfaces/collection"))
               (:file "interfaces/set"
                :depends-on ("package" "interfaces/collection"))
               (:file "interfaces/queue"
                :depends-on ("package" "interfaces/collection"))
               (:file "interfaces/map"
                :depends-on ("package"))
               (:file "interfaces/ordered-map"
                :depends-on ("package" "interfaces/map"))

               ;; IMPLEMENTATIONS
               (:file "smart-list"
                :depends-on ("package" "interfaces/list" "interfaces/queue"))
               (:file "ordered-list-queue"
                :depends-on ("package" "interfaces/queue"))
               (:file "arraylist"
                :depends-on ("package" "interfaces/list" "smart-list"))
               (:file "doubly-linked-list"
                :depends-on ("package" "interfaces/list"))
               (:file "hashmap"
                   :depends-on ("package" "interfaces/map"))
               (:file "hashset"
                   :depends-on ("package" "interfaces/set" "hashmap"))
               (:file "hashbag"
                   :depends-on ("package" "interfaces/set" "hashmap"))
               (:file "linked-hashmap"
                   :depends-on ("package" "interfaces/map"))
               (:file "linked-hashset"
                   :depends-on ("package" "interfaces/set" "linked-hashmap"))
               (:file "bimap"
                   :depends-on ("package" "interfaces/map"))
               (:file "hashmultimap"
                :depends-on ("package" "interfaces/collection"))
               (:file "tree-map"
                :depends-on ("package" "interfaces/ordered-map"))
               (:file "red-black-tree-map"
                :depends-on ("package" "interfaces/ordered-map" "tree-map"))
               ;; ;; (:file "linked-hashmultimap"
               ;; ;;           :depends-on ("package" "interfaces/map"))
               ;; Note: The dictionary class is not fully integrated into the naming conventions
               (:file "dictionary"
                   :depends-on ("package"))
               (:file "fibonacci-heap"
                :depends-on ("package")))
  :in-order-to ((test-op (load-op "abstract-data-types/test")))
  :perform (test-op (op c) (unless (symbol-call :fiveam :run! :abstract-data-types)
                             (error "Test failure")))
  :depends-on (#:closer-mop))

(defsystem #:abstract-data-types/test
  :description "MERS Toolkit: Abstract Data Types Test Suite"
  :author "David Wang"
  :maintainer "MIT MERS Group"
  :pathname "abstract-data-types/tests/"
  :components ((:file "package")
               (:file "test-suite"
                :depends-on ("package"))
               (:file "test-list"
                :depends-on ("package" "test-suite"))
               (:file "test-ordered-list-queue"
                :depends-on ("package" "test-suite"))
               (:file "test-smart-list"
                :depends-on ("package" "test-list" "test-suite"))
               (:file "test-arraylist"
                :depends-on ("package" "test-list" "test-suite"))
               (:file "test-doubly-linked-list"
                :depends-on ("package" "test-list" "test-suite"))
               (:file "test-linked-hashmap"
                   :depends-on ("package" "test-suite"))
               (:file "test-linked-hashset"
                   :depends-on ("package" "test-suite"))
               (:file "test-dictionary"
                   :depends-on ("package" "test-suite"))
               (:file "test-fibonacci-heap"
                :depends-on ("package" "test-suite")))
  :depends-on (#:fiveam #:abstract-data-types))
