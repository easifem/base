!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Sort the columns of a CSR matrix

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRSort
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: a(5)
INTEGER(I4B) :: ja(5), ia(3)

! Row 1 has three elements and row 2 has two
ia = [1, 4, 6]

! Test 1: sort the column indices and the values
a = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP]
ja = [3, 1, 2, 2, 1]
CALL CSRSort(2, a, ja, ia, .TRUE.)
CALL OK(ALL(ja .EQ. [1, 2, 3, 1, 2]), &
        "column indices")
CALL OK(ALL(ABS(a - &
            [2.0_DFP, 3.0_DFP, 1.0_DFP, 5.0_DFP, 4.0_DFP]) .LT. tol), &
        "values")

! Test 2: sort only the column indices
a = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP]
ja = [3, 1, 2, 2, 1]
CALL CSRSort(2, a, ja, ia, .FALSE.)
CALL OK(ALL(ja .EQ. [1, 2, 3, 1, 2]), &
        "only the pattern: column indices")
CALL OK(ALL(ABS(a - &
            [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP]) .LT. tol), &
        "only the pattern: values stay the same")

END PROGRAM main
