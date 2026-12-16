!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Display in an OpenMP parallel region
!
! The critical section keeps the output of the threads apart.
! The order of the threads can change from run to run.
! It only shows the output of `Display`. It is not a test.

PROGRAM main
USE Display_Method, ONLY: Display
USE GlobalData, ONLY: I4B
USE OMP_LIB, ONLY: OMP_GET_THREAD_NUM
IMPLICIT NONE

INTEGER(I4B) :: tid
INTEGER(I4B) :: vec(3)

vec = [10, 20, 30]

PRINT "(/,A)", "## The main thread"
CALL Display(msg="main thread")

PRINT "(/,A)", "## Four threads, each with its own settings"
!$OMP PARALLEL NUM_THREADS(4) DEFAULT(SHARED) PRIVATE(tid)
tid = OMP_GET_THREAD_NUM()
!$OMP CRITICAL
CALL Display(val=tid, msg="thread ")
CALL Display(val=vec + tid, msg="vec", orient="row")
!$OMP END CRITICAL
!$OMP END PARALLEL

END PROGRAM main
