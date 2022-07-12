;;;; Copyright (c) 2014 Massachusetts Institute of Technology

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
;;;;   Eric Timmons

(in-package :ipopt-cffi)

(define-foreign-library libipopt
  (:windows "IpOpt-vc10.dll" :search-path "C:/Program Files (x86)/Ipopt-3.11.0/lib/Win32/ReleaseMKL/")
  (t (:default "libipopt")))

(define-foreign-library libiomp5md
  (:windows "libiomp5md.dll" :search-path "C:/Program Files (x86)/Ipopt-3.11.0/lib/Win32/ReleaseMKL/"))

(define-foreign-library libipoptfss
  (:windows "IpOptFSS.dll" :search-path "C:/Program Files (x86)/Ipopt-3.11.0/lib/Win32/ReleaseMKL/"))

;; OSX (darwin platform) required libraries
;; See README.md file for installation instructions.
(define-foreign-library libm
  (:darwin "libm.dylib"))
(define-foreign-library libdl
  (:darwin "libdl.dylib"))

(define-foreign-library libopenblas
  (:darwin "libopenblas.dylib" :search-path "/usr/local/opt/openblas/lib/"))

(define-foreign-library libmpiseq
  (:darwin "libmpiseq.dylib"))

;; (define-foreign-library libmpi_mpifh
;;   (:darwin "libmpi_mpifh.dylib"))
;; (define-foreign-library libmpi_cxx
;;   (:darwin "libmpi_cxx.dylib"))

(define-foreign-library libpord
  (:darwin "libpord.dylib"))

(define-foreign-library libmumps_common
  (:darwin "libmumps_common.dylib"))

;; (define-foreign-library libscalapack
;;   (:darwin "libscalapack.dylib"))

(define-foreign-library libdmumps
  (:darwin "libdmumps.dylib"))

(use-foreign-library libiomp5md)
(use-foreign-library libipoptfss)

(use-foreign-library libm)
                                        ; (use-foreign-library libdl)
(use-foreign-library libopenblas)
(use-foreign-library libmpiseq)
;; (use-foreign-library libmpi_mpifh)
;; (use-foreign-library libmpi_cxx)
(use-foreign-library libpord)
(use-foreign-library libmumps_common)
;;(use-foreign-library libscalapack)
(use-foreign-library libdmumps)

(use-foreign-library libipopt)
