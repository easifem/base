!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Transpose a rectangular CSR matrix

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRRectToCSC
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: a(3), ao(3)
INTEGER(I4B) :: ja(3), jao(3)

! Test 1: the rows of the matrix are (1, 0, 2) and (0, -3, 0)
BLOCK
  INTEGER(I4B) :: ia(3), iao(4)

  a = [1.0_DFP, 2.0_DFP, -3.0_DFP]
  ja = [1, 3, 2]
  ia = [1, 3, 4]
  CALL CSRRectToCSC(2, 3, 1, 1, a, ja, ia, ao, jao, iao)
  CALL OK(ALL(ABS(ao - [1.0_DFP, -3.0_DFP, 2.0_DFP]) .LT. tol), &
          "2 x 3 matrix: values")
  CALL OK(ALL(jao .EQ. [1, 2, 1]), &
          "2 x 3 matrix: column indices")
  CALL OK(ALL(iao .EQ. [1, 2, 3, 4]), &
          "2 x 3 matrix: row starts")
END BLOCK

! Test 2: the rows of the matrix are (1, 0), (0, 2) and (3, 0)
BLOCK
  INTEGER(I4B) :: ia(4), iao(3)

  a = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  ja = [1, 2, 1]
  ia = [1, 2, 3, 4]
  CALL CSRRectToCSC(3, 2, 1, 1, a, ja, ia, ao, jao, iao)
  CALL OK(ALL(ABS(ao - [1.0_DFP, 3.0_DFP, 2.0_DFP]) .LT. tol), &
          "3 x 2 matrix: values")
  CALL OK(ALL(jao .EQ. [1, 3, 2]), &
          "3 x 2 matrix: column indices")
  CALL OK(ALL(iao .EQ. [1, 3, 4]), &
          "3 x 2 matrix: row starts")
END BLOCK

END PROGRAM main
