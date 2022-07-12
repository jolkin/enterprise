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

(include "coin/IpStdCInterface.h")

(cenum application-return-status
       ((:solve-succeeded "Solve_Succeeded"))
       ((:solved-to-acceptable-level "Solved_To_Acceptable_Level"))
       ((:infeasible-problem-detected "Infeasible_Problem_Detected"))
       ((:search-direction-becomes-too-small "Search_Direction_Becomes_Too_Small"))
       ((:diverging-iterates "Diverging_Iterates"))
       ((:user-requested-stop "User_Requested_Stop"))
       ((:feasible-point-found "Feasible_Point_Found"))
       ;;
       ((:maximum-iterations-exceeded "Maximum_Iterations_Exceeded"))
       ((:restoration-failed "Restoration_Failed"))
       ((:error-in-step-computation "Error_In_Step_Computation"))
       ((:maximum-cputime-exceeded "Maximum_CpuTime_Exceeded"))
       ((:not-enough-degrees-of-freedom "Not_Enough_Degrees_Of_Freedom"))
       ((:invalid-problem-definition "Invalid_Problem_Definition"))
       ((:invalid-option "Invalid_Option"))
       ((:invalid-number-detected "Invalid_Number_Detected"))
       ;;
       ((:unrecoverable-exception "Unrecoverable_Exception"))
       ((:nonipopt-exception-thrown "NonIpopt_Exception_Thrown"))
       ((:insufficient-memory "Insufficient_Memory"))
       ((:internal-error "Internal_Error")))

;; just to read version number
(include "coin/IpoptConfig.h")
(constant (+ipopt-version-major+ "IPOPT_VERSION_MAJOR")
          :type integer)
(constant (+ipopt-version-minor+ "IPOPT_VERSION_MINOR")
          :type integer)
(constant (+ipopt-version-release+ "IPOPT_VERSION_RELEASE")
          :type integer)
