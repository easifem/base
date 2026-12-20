!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Copy a CSR matrix

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRCopy
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: a(5), ao(7)
INTEGER(I4B) :: ja(5), ia(4), jao(7), iao(4)

a = [2.0_DFP, 1.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP]
ja = [1, 3, 2, 1, 3]
ia = [1, 3, 4, 6]

! Test 1: copy the matrix to the start of the arrays
CALL CSRCopy(3, a, ja, ia, ao, jao, iao, 1, 1)
CALL OK(ALL(ABS(ao(1:5) - &
            [2.0_DFP, 1.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP]) .LT. tol), &
        "values")
CALL OK(ALL(jao(1:5) .EQ. [1, 3, 2, 1, 3]), &
        "column indices")
CALL OK(ALL(iao .EQ. [1, 3, 4, 6]), &
        "row starts")

! Test 2: ipos = 3 leaves two elements free before the copy
ao = 0.0_DFP
jao = 0
CALL CSRCopy(3, a, ja, ia, ao, jao, iao, 3, 1)
CALL OK(ALL(ABS(ao - &
            [0.0_DFP, 0.0_DFP, 2.0_DFP, 1.0_DFP, 3.0_DFP, 4.0_DFP, &
              5.0_DFP]) .LT. tol), &
        "ipos = 3: values")
CALL OK(ALL(jao .EQ. [0, 0, 1, 3, 2, 1, 3]), &
        "ipos = 3: column indices")
CALL OK(ALL(iao .EQ. [3, 5, 6, 8]), &
        "ipos = 3: row starts")

! Test 3: job = 0 copies only the pattern
ao = 0.0_DFP
CALL CSRCopy(3, a, ja, ia, ao, jao, iao, 1, 0)
CALL OK(ALL(jao(1:5) .EQ. [1, 3, 2, 1, 3]), &
        "only the pattern: column indices")
CALL OK(ALL(ABS(ao) .LT. tol), "only the pattern: values stay the same")

END PROGRAM main
