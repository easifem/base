!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Expand a symmetric sparse matrix to full CSR format

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: SSRToCSR
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
! Test 1: the input is the lower triangle of
!   | 2 1 0 |
!   | 1 3 4 |
!   | 0 4 5 |
BLOCK
  REAL(DFP) :: a(5), ao(7)
  INTEGER(I4B) :: ja(5), ia(4), jao(7), iao(4), indu(3), iwk(4), ierr

  a = [2.0_DFP, 1.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP]
  ja = [1, 1, 2, 2, 3]
  ia = [1, 2, 4, 6]
  ! job = 3 sorts the columns, value2 = 1 also computes the values
  CALL SSRToCSR(3, 1, 3, a, ja, ia, 7, ao, jao, iao, indu, iwk, ierr)
  CALL OK(ierr .EQ. 0, "success")
  CALL OK(ALL(ABS(ao - &
              [2.0_DFP, 1.0_DFP, 1.0_DFP, 3.0_DFP, 4.0_DFP, 4.0_DFP, &
                5.0_DFP]) .LT. tol), &
          "values")
  CALL OK(ALL(jao .EQ. [1, 2, 1, 2, 3, 2, 3]), &
          "column indices")
  CALL OK(ALL(iao .EQ. [1, 3, 6, 8]), &
          "row starts")
  CALL OK(ALL(indu .EQ. [1, 4, 7]), &
          "start of the upper part of each row")

  ! The result has 7 elements, but there is room for 5
  CALL SSRToCSR(3, 1, 3, a, ja, ia, 5, ao, jao, iao, indu, iwk, ierr)
  CALL OK(ierr .EQ. 7, "arrays too small: needed size")
END BLOCK

! Test 2: for a full matrix the result is A + TRANSPOSE(A) - diagonal.
! The rows of A are (1, 2) and (3, 4).
BLOCK
  REAL(DFP) :: a(4), ao(6)
  INTEGER(I4B) :: ja(4), ia(3), jao(6), iao(3), indu(2), iwk(3), ierr

  a = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP]
  ja = [1, 2, 1, 2]
  ia = [1, 3, 5]
  CALL SSRToCSR(3, 1, 2, a, ja, ia, 6, ao, jao, iao, indu, iwk, ierr)
  CALL OK(ierr .EQ. 0, "full matrix: success")
  CALL OK(ALL(iao .EQ. [1, 3, 5]), &
          "full matrix: row starts")
  CALL OK(ALL(ABS(ao(1:4) - [1.0_DFP, 5.0_DFP, 5.0_DFP, 4.0_DFP]) .LT. tol), &
          "full matrix: values")
  CALL OK(ALL(jao(1:4) .EQ. [1, 2, 1, 2]), &
          "full matrix: column indices")
END BLOCK

END PROGRAM main
