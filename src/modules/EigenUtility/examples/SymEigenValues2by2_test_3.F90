!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: SymEigenValues2by2 with very small and very large entries
!
! The matrix [0, 1; 1, 0] has the eigenvalues -1 and 1.

PROGRAM main
USE EigenUtility, ONLY: SymEigenValues2by2
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-5_DFP
REAL(DFP), PARAMETER :: mat(2, 2) = &
                        RESHAPE([0.0_DFP, 1.0_DFP, 1.0_DFP, 0.0_DFP], [2, 2])
REAL(DFP) :: w(2), fac

! Test 1: the squares of the entries underflow
fac = 100.0_DFP * TINY(1.0_DFP)
w = SymEigenValues2by2(fac * mat) / fac
CALL OK(ALL(ABS(w - [-1.0_DFP, 1.0_DFP]) .LT. tol), "very small entries")

! Test 2: the squares of the entries overflow
fac = 0.01_DFP * HUGE(1.0_DFP)
w = SymEigenValues2by2(fac * mat) / fac
CALL OK(ALL(ABS(w - [-1.0_DFP, 1.0_DFP]) .LT. tol), "very large entries")

END PROGRAM main
