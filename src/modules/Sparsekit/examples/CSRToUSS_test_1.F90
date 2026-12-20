!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Convert a CSR matrix to unsymmetric sparse skyline format

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRToUSS
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
! Test 1: the matrix is
!   | 2 1 8 |
!   | 3 4 0 |
!   | 0 6 7 |
BLOCK
  REAL(DFP) :: a(7), diag(3), al(2), au(2)
  INTEGER(I4B) :: ja(7), ia(4), jal(2), ial(4), jau(2), iau(4)

  a = [2.0_DFP, 1.0_DFP, 8.0_DFP, 3.0_DFP, 4.0_DFP, 6.0_DFP, 7.0_DFP]
  ja = [1, 2, 3, 1, 2, 2, 3]
  ia = [1, 4, 6, 8]
  CALL CSRToUSS(3, a, ja, ia, diag, al, jal, ial, au, jau, iau)
  CALL OK(ALL(ABS(diag - [2.0_DFP, 4.0_DFP, 7.0_DFP]) .LT. tol), &
          "diagonal")
  CALL OK(ALL(ABS(al - [3.0_DFP, 6.0_DFP]) .LT. tol), &
          "lower triangle: values")
  CALL OK(ALL(jal .EQ. [1, 2]), &
          "lower triangle: column indices")
  CALL OK(ALL(ial .EQ. [1, 1, 2, 3]), &
          "lower triangle: row starts")
  CALL OK(ALL(ABS(au - [1.0_DFP, 8.0_DFP]) .LT. tol), &
          "upper triangle: values")
  CALL OK(ALL(jau .EQ. [1, 1]), &
          "upper triangle: row indices")
  CALL OK(ALL(iau .EQ. [1, 1, 2, 3]), &
          "upper triangle: column starts")
END BLOCK

! Test 2: A(1, 1) is missing. The rows are (0, 1) and (2, 3).
BLOCK
  REAL(DFP) :: a(3), diag(2), al(1), au(1)
  INTEGER(I4B) :: ja(3), ia(3), jal(1), ial(3), jau(1), iau(3)

  a = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  ja = [2, 1, 2]
  ia = [1, 2, 4]
  CALL CSRToUSS(2, a, ja, ia, diag, al, jal, ial, au, jau, iau)
  CALL OK(ALL(ABS(diag - [0.0_DFP, 3.0_DFP]) .LT. tol), &
          "missing diagonal element is zero")
END BLOCK

END PROGRAM main
