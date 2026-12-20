!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Convert a coordinate matrix to a CSR matrix

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: COOToCSR
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
! Test 1: the elements are not in order. The matrix is
!   | 2 0 1 |
!   | 0 3 0 |
!   | 4 0 5 |
BLOCK
  REAL(DFP) :: a(5), ao(5)
  INTEGER(I4B) :: ir(5), jc(5), jao(5), iao(4)

  a = [5.0_DFP, 3.0_DFP, 2.0_DFP, 4.0_DFP, 1.0_DFP]
  ir = [3, 2, 1, 3, 1]
  jc = [3, 2, 1, 1, 3]
  CALL COOToCSR(3, 5, a, ir, jc, ao, jao, iao)
  CALL OK(ALL(iao .EQ. [1, 3, 4, 6]), &
          "row starts")
  ! Row 3 keeps the order of the input: column 3 comes before column 1
  CALL OK(ALL(ABS(ao - &
              [2.0_DFP, 1.0_DFP, 3.0_DFP, 5.0_DFP, 4.0_DFP]) .LT. tol), &
          "values")
  CALL OK(ALL(jao .EQ. [1, 3, 2, 3, 1]), &
          "column indices")
END BLOCK

! Test 2: the routine does not add duplicate elements
BLOCK
  REAL(DFP) :: a(2), ao(2)
  INTEGER(I4B) :: ir(2), jc(2), jao(2), iao(2)

  a = [1.0_DFP, 2.0_DFP]
  ir = [1, 1]
  jc = [1, 1]
  CALL COOToCSR(1, 2, a, ir, jc, ao, jao, iao)
  CALL OK(ALL(iao .EQ. [1, 3]), &
          "duplicates: row starts")
  CALL OK(ALL(ABS(ao - [1.0_DFP, 2.0_DFP]) .LT. tol), &
          "duplicates: values")
  CALL OK(ALL(jao .EQ. [1, 1]), &
          "duplicates: column indices")
END BLOCK

END PROGRAM main
