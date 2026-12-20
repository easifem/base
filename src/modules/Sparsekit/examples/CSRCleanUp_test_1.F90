!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Remove duplicate entries and zeros from a CSR matrix

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRCleanUp
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: a(5)
INTEGER(I4B) :: ja(5), ia(3), indu(2), iwk(3)

! In all tests, row 1 contains column 2 twice, with values 1 and 3.
! Row 2 contains a zero in column 1.

! Test 1: job = 1 adds the duplicates and drops the zero
a = [1.0_DFP, 2.0_DFP, 3.0_DFP, 5.0_DFP, 0.0_DFP]
ja = [2, 1, 2, 2, 1]
ia = [1, 4, 6]
CALL CSRCleanUp(1, 1, 2, a, ja, ia, indu, iwk)
CALL OK(ALL(ia .EQ. [1, 3, 4]), &
        "job = 1: row starts")
CALL OK(ALL(ABS(a(1:3) - [4.0_DFP, 2.0_DFP, 5.0_DFP]) .LT. tol), &
        "job = 1: values")
CALL OK(ALL(ja(1:3) .EQ. [2, 1, 2]), &
        "job = 1: column indices")

! Test 2: job = 3 also sorts the columns
a = [1.0_DFP, 2.0_DFP, 3.0_DFP, 5.0_DFP, 0.0_DFP]
ja = [2, 1, 2, 2, 1]
ia = [1, 4, 6]
CALL CSRCleanUp(3, 1, 2, a, ja, ia, indu, iwk)
CALL OK(ALL(ia .EQ. [1, 3, 4]), &
        "job = 3: row starts")
CALL OK(ALL(ABS(a(1:3) - [2.0_DFP, 4.0_DFP, 5.0_DFP]) .LT. tol), &
        "job = 3: values")
CALL OK(ALL(ja(1:3) .EQ. [1, 2, 2]), &
        "job = 3: column indices")
CALL OK(ALL(indu .EQ. [1, 3]), &
        "job = 3: start of the upper part of each row")

! Test 3: value2 = 0 uses only the pattern, so the zero stays
ja = [2, 1, 2, 2, 1]
ia = [1, 4, 6]
CALL CSRCleanUp(3, 0, 2, a, ja, ia, indu, iwk)
CALL OK(ALL(ia .EQ. [1, 3, 5]), &
        "only the pattern: row starts")
CALL OK(ALL(ja(1:4) .EQ. [1, 2, 1, 2]), &
        "only the pattern: column indices")

END PROGRAM main
