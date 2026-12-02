!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing MakeDiagonalCopies_, which does not allocate

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealMatrix_Method, ONLY: MakeDiagonalCopies_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP) :: a(2, 2), expected(4, 4)

a = RESHAPE([1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP], [2, 2])
expected = 0.0_DFP
expected(1:2, 1:2) = a
expected(3:4, 3:4) = a

! Test 1: copies of the top-left block of mat, in place
BLOCK
  REAL(DFP) :: mat(4, 4)
  mat = 0.0_DFP
  mat(1:2, 1:2) = a
  CALL MakeDiagonalCopies_(mat, 2_I4B, 2_I4B, 2_I4B)
  CALL OK(ALL(mat .EQ. expected), "MakeDiagonalCopies1_: values")
END BLOCK

! Test 2: copies from one array into a larger array
BLOCK
  REAL(DFP) :: to(4, 4)
  to = 0.0_DFP
  CALL MakeDiagonalCopies_(from=a, to=to, ncopy=2_I4B)
  CALL OK(ALL(to .EQ. expected), "MakeDiagonalCopies2_: values")
END BLOCK

! Test 3: MakeDiagonalCopies2_ does not touch off-diagonal blocks
BLOCK
  REAL(DFP) :: to(4, 4)
  to = -1.0_DFP
  CALL MakeDiagonalCopies_(from=a, to=to, ncopy=2_I4B)
  CALL OK(ALL(to(1:2, 3:4) .EQ. -1.0_DFP), &
          "MakeDiagonalCopies2_: off-diagonal kept")
END BLOCK

END PROGRAM main
