!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing MakeDiagonalCopies with 2D arrays and RealMatrix_

PROGRAM main
USE BaseType, ONLY: RealMatrix_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealMatrix_Method, ONLY: Initiate
USE RealMatrix_Method, ONLY: MakeDiagonalCopies
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP) :: a(2, 3), expected(4, 6)

! a = [1 3 5; 2 4 6]
a = RESHAPE([1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP, 6.0_DFP], &
            [2, 3])
! expected = [a 0; 0 a]
expected = 0.0_DFP
expected(1:2, 1:3) = a
expected(3:4, 4:6) = a

! Test 1: in-place copies of an allocatable 2D array
BLOCK
  REAL(DFP), ALLOCATABLE :: mat(:, :)
  mat = a
  CALL MakeDiagonalCopies(mat, 2_I4B)
  CALL OK(ALL(SHAPE(mat) .EQ. [4, 6]), "MakeDiagonalCopies1: shape")
  CALL OK(ALL(mat .EQ. expected), "MakeDiagonalCopies1: values")
END BLOCK

! Test 2: copies from one 2D array into another
BLOCK
  REAL(DFP), ALLOCATABLE :: to(:, :)
  CALL MakeDiagonalCopies(from=a, to=to, ncopy=2_I4B)
  CALL OK(ALL(SHAPE(to) .EQ. [4, 6]), "MakeDiagonalCopies2: shape")
  CALL OK(ALL(to .EQ. expected), "MakeDiagonalCopies2: values")
END BLOCK

! Test 3: in-place copies of a RealMatrix_
BLOCK
  TYPE(RealMatrix_) :: obj
  CALL Initiate(obj, a)
  CALL MakeDiagonalCopies(obj, 2_I4B)
  CALL OK(ALL(obj%val .EQ. expected), "MakeDiagonalCopies3: values")
END BLOCK

! Test 4: copies from one RealMatrix_ into another
BLOCK
  TYPE(RealMatrix_) :: from, to
  CALL Initiate(from, a)
  CALL MakeDiagonalCopies(from=from, to=to, ncopy=2_I4B)
  CALL OK(ALL(to%val .EQ. expected), "MakeDiagonalCopies4: values")
END BLOCK

! Test 5: one copy gives the input back
BLOCK
  REAL(DFP), ALLOCATABLE :: mat(:, :)
  mat = a
  CALL MakeDiagonalCopies(mat, 1_I4B)
  CALL OK(ALL(mat .EQ. a), "MakeDiagonalCopies1: ncopy = 1")
END BLOCK

END PROGRAM main
