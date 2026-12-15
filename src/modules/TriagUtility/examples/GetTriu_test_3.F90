!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: GetTriu when the shape of lu is not the shape of A

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TriagUtility, ONLY: GetTriu

IMPLICIT NONE

! Test 1: lu is larger than A, the triangle is in lu(1:3, 1:3)
BLOCK
  INTEGER(I4B) :: a(3, 3), lu(4, 4), expected(3, 3)

  ! rows of a: 1 2 3, 4 5 6, 7 8 9
  a = RESHAPE([1, 4, 7, 2, 5, 8, 3, 6, 9], [3, 3])
  expected = RESHAPE([1, 0, 0, 2, 5, 0, 3, 6, 9], [3, 3])
  lu = -1_I4B
  CALL GetTriu(A=a, lu=lu)
  CALL OK(ALL(lu(1:3, 1:3) .EQ. expected), "larger lu: triangle")
  CALL OK(ALL(lu(4, :) .EQ. 0_I4B) .AND. ALL(lu(:, 4) .EQ. 0_I4B), &
          "larger lu: zero elsewhere")
END BLOCK

! Test 2: lu is smaller than A, it is a part of a larger matrix, so that
! a write outside lu is visible
BLOCK
  REAL(DFP) :: a(3, 3), lu(3, 3)

  a = RESHAPE([1.0_DFP, 4.0_DFP, 7.0_DFP, 2.0_DFP, 5.0_DFP, 8.0_DFP, &
               3.0_DFP, 6.0_DFP, 9.0_DFP], [3, 3])
  lu = -1.0_DFP
  CALL GetTriu(A=a, lu=lu(:, 1:2))
  CALL OK(ALL(lu(:, 1) .EQ. [1.0_DFP, 0.0_DFP, 0.0_DFP]), &
          "smaller lu: column 1")
  CALL OK(ALL(lu(:, 2) .EQ. [2.0_DFP, 5.0_DFP, 0.0_DFP]), &
          "smaller lu: column 2")
  CALL OK(ALL(lu(:, 3) .EQ. -1.0_DFP), "smaller lu: nothing outside")
END BLOCK

END PROGRAM main
