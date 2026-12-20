!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Copy an MSR matrix

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: MSRCopy
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: a(6), ao(6)
INTEGER(I4B) :: ja(6), jao(6)

! a(4) is not used
a = [2.0_DFP, 3.0_DFP, 5.0_DFP, 0.0_DFP, 1.0_DFP, 4.0_DFP]
ja = [5, 6, 6, 7, 3, 1]

! Test 1: copy the matrix
CALL MSRCopy(3, a, ja, ao, jao, 1)
CALL OK(ALL(ABS(ao(1:3) - [2.0_DFP, 3.0_DFP, 5.0_DFP]) .LT. tol), &
        "diagonal")
CALL OK(ALL(ABS(ao(5:6) - [1.0_DFP, 4.0_DFP]) .LT. tol), &
        "other elements")
CALL OK(ALL(jao .EQ. [5, 6, 6, 7, 3, 1]), &
        "pointers and column indices")

! Test 2: job = 0 copies only the pattern
ao = 0.0_DFP
jao = 0
CALL MSRCopy(3, a, ja, ao, jao, 0)
CALL OK(ALL(jao .EQ. [5, 6, 6, 7, 3, 1]), &
        "only the pattern: pointers and column indices")
CALL OK(ALL(ABS(ao) .LT. tol), "only the pattern: values stay the same")

END PROGRAM main
