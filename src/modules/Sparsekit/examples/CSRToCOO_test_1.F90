!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Convert a CSR matrix to a coordinate matrix

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRToCOO
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
! The matrix in the tests is
!   | 2 0 1 |
!   | 0 3 0 |
!   | 4 0 5 |
REAL(DFP) :: a(5), ao(5)
INTEGER(I4B) :: ja(5), ia(4), ir(5), jc(5), nnz, ierr

a = [2.0_DFP, 1.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP]
ja = [1, 3, 2, 1, 3]
ia = [1, 3, 4, 6]

! Test 1: job = 3 computes all three arrays
CALL CSRToCOO(3, 3, 5, a, ja, ia, nnz, ao, ir, jc, ierr)
CALL OK(ierr .EQ. 0 .AND. nnz .EQ. 5, "success")
CALL OK(ALL(ir .EQ. [1, 1, 2, 3, 3]), &
        "row indices")
CALL OK(ALL(jc .EQ. [1, 3, 2, 1, 3]), &
        "column indices")
CALL OK(ALL(ABS(ao - &
            [2.0_DFP, 1.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP]) .LT. tol), &
        "values")

! Test 2: job = 1 computes only the row indices
ir = 0
jc = 0
CALL CSRToCOO(3, 1, 5, a, ja, ia, nnz, ao, ir, jc, ierr)
CALL OK(ALL(ir .EQ. [1, 1, 2, 3, 3]), &
        "job = 1: row indices")
CALL OK(ALL(jc .EQ. 0), "job = 1: column indices stay the same")

! Test 3: the matrix has 5 elements, but there is room for 4
CALL CSRToCOO(3, 3, 4, a, ja, ia, nnz, ao, ir, jc, ierr)
CALL OK(ierr .EQ. 1, "arrays too small")

END PROGRAM main
