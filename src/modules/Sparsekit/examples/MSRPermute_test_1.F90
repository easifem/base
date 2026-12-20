!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Permute the rows and columns of an MSR matrix

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: MSRPermute
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: a(6), ao(6)
INTEGER(I4B) :: ja(6), jao(6), perm(3)

! Index 1 moves to 2, index 2 to 3, and index 3 to 1
!   | 2 0 1 |    | 5 4 0 |
!   | 0 3 0 |    | 1 2 0 |
!   | 4 0 5 |    | 0 0 3 |
a = [2.0_DFP, 3.0_DFP, 5.0_DFP, 0.0_DFP, 1.0_DFP, 4.0_DFP]
ja = [5, 6, 6, 7, 3, 1]
perm = [2, 3, 1]
CALL MSRPermute(3, a, ja, ao, jao, perm, 1)

CALL OK(ALL(ABS(ao(1:3) - [5.0_DFP, 2.0_DFP, 3.0_DFP]) .LT. tol), &
        "diagonal")
CALL OK(ALL(ABS(ao(5:6) - [4.0_DFP, 1.0_DFP]) .LT. tol), &
        "other elements")
CALL OK(ALL(jao(1:4) .EQ. [5, 6, 7, 7]), &
        "row starts")
CALL OK(ALL(jao(5:6) .EQ. [2, 1]), &
        "column indices")

END PROGRAM main
