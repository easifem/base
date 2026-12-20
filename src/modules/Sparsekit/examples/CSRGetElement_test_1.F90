!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Get one element of a CSR matrix

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRGetElement
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: a(5), val
INTEGER(I4B) :: ja(5), ia(4), iadd

! The matrix in the tests is
!   | 2 0 1 |
!   | 0 3 0 |
!   | 4 0 5 |
a = [2.0_DFP, 1.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP]
ja = [1, 3, 2, 1, 3]
ia = [1, 3, 4, 6]

! Test 1: the matrix stores A(3, 3) at position 5
val = CSRGetElement(3, 3, a, ja, ia, iadd, .TRUE.)
CALL OK(ABS(val - 5.0_DFP) .LT. tol, "value of A(3, 3)")
CALL OK(iadd .EQ. 5, "position of A(3, 3)")

! Test 2: the matrix does not store A(1, 2)
val = CSRGetElement(1, 2, a, ja, ia, iadd, .TRUE.)
CALL OK(ABS(val) .LT. tol, "missing element is zero")
CALL OK(iadd .EQ. 0, "missing element has position 0")

! Test 3: row 1 is not sorted
a(1:2) = [1.0_DFP, 2.0_DFP]
ja(1:2) = [3, 1]
val = CSRGetElement(1, 1, a, ja, ia, iadd, .FALSE.)
CALL OK(ABS(val - 2.0_DFP) .LT. tol, "not sorted: value of A(1, 1)")
CALL OK(iadd .EQ. 2, "not sorted: position of A(1, 1)")

END PROGRAM main
