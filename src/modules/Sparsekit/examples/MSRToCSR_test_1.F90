!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Convert a modified sparse row matrix to a CSR matrix

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: MSRToCSR
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
! Test 1: the matrix is
!   | 2 0 1 |
!   | 0 3 0 |
!   | 4 0 5 |
BLOCK
  REAL(DFP) :: a(6), ao(5), wk(3)
  INTEGER(I4B) :: ja(6), jao(5), iao(4), iwk(4)

  a = [2.0_DFP, 3.0_DFP, 5.0_DFP, 0.0_DFP, 1.0_DFP, 4.0_DFP]
  ja = [5, 6, 6, 7, 3, 1]
  CALL MSRToCSR(3, a, ja, ao, jao, iao, wk, iwk)
  CALL OK(ALL(ABS(ao - &
              [2.0_DFP, 1.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP]) .LT. tol), &
          "values")
  CALL OK(ALL(jao .EQ. [1, 3, 2, 1, 3]), &
          "column indices")
  CALL OK(ALL(iao .EQ. [1, 3, 4, 6]), &
          "row starts")
END BLOCK

! Test 2: the result also contains the zero on the diagonal.
! The rows are (0, 1) and (2, 3).
BLOCK
  REAL(DFP) :: a(5), ao(4), wk(2)
  INTEGER(I4B) :: ja(5), jao(4), iao(3), iwk(3)

  a = [0.0_DFP, 3.0_DFP, 0.0_DFP, 1.0_DFP, 2.0_DFP]
  ja = [4, 5, 6, 2, 1]
  CALL MSRToCSR(2, a, ja, ao, jao, iao, wk, iwk)
  CALL OK(ALL(ABS(ao - [0.0_DFP, 1.0_DFP, 2.0_DFP, 3.0_DFP]) .LT. tol), &
          "zero on the diagonal: values")
  CALL OK(ALL(jao .EQ. [1, 2, 1, 2]), &
          "zero on the diagonal: column indices")
  CALL OK(ALL(iao .EQ. [1, 3, 5]), &
          "zero on the diagonal: row starts")
END BLOCK

END PROGRAM main
