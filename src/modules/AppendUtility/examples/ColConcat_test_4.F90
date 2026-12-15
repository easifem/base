!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Join columns of vectors and matrices with ColConcat

PROGRAM main
USE AppendUtility, ONLY: ColConcat
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

! Test 1: two real vectors, the shorter one gets zeros at the end
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  REAL(DFP) :: expected(3, 2)

  ans = ColConcat(a=[1.0_DFP, 2.0_DFP], b=[3.0_DFP, 4.0_DFP, 5.0_DFP])
  expected(:, 1) = [1.0_DFP, 2.0_DFP, 0.0_DFP]
  expected(:, 2) = [3.0_DFP, 4.0_DFP, 5.0_DFP]
  CALL OK(ALL(SHAPE(ans) .EQ. [3, 2]), "real vectors: shape")
  CALL OK(ALL(ABS(ans - expected) .LT. tol), "real vectors: values")
END BLOCK

! Test 2: int matrix and int vector
BLOCK
  INTEGER(I4B), ALLOCATABLE :: ans(:, :)
  INTEGER(I4B) :: a(2, 2)
  a = RESHAPE([1, 2, 3, 4], [2, 2])

  ! the vector is longer than the columns of the matrix
  ans = ColConcat(a=a, b=[5, 6, 7])
  CALL OK(ALL(SHAPE(ans) .EQ. [3, 3]), "matrix, long vector: shape")
  CALL OK(ALL(ans .EQ. RESHAPE([1, 2, 0, 3, 4, 0, 5, 6, 7], [3, 3])), &
          "matrix, long vector: values")

  ! the vector is shorter than the columns of the matrix
  ans = ColConcat(a=a, b=[5])
  CALL OK(ALL(SHAPE(ans) .EQ. [2, 3]), "matrix, short vector: shape")
  CALL OK(ALL(ans .EQ. RESHAPE([1, 2, 3, 4, 5, 0], [2, 3])), &
          "matrix, short vector: values")
END BLOCK

! Test 3: int vector and int matrix
BLOCK
  INTEGER(I4B), ALLOCATABLE :: ans(:, :)
  INTEGER(I4B) :: b(2, 2)
  b = RESHAPE([1, 2, 3, 4], [2, 2])

  ans = ColConcat(a=[5, 6, 7], b=b)
  CALL OK(ALL(SHAPE(ans) .EQ. [3, 3]), "long vector, matrix: shape")
  CALL OK(ALL(ans .EQ. RESHAPE([5, 6, 7, 1, 2, 0, 3, 4, 0], [3, 3])), &
          "long vector, matrix: values")
END BLOCK

! Test 4: two int matrices with different numbers of rows
BLOCK
  INTEGER(I4B), ALLOCATABLE :: ans(:, :)
  INTEGER(I4B) :: a(2, 2), b(3, 1)
  a = RESHAPE([1, 2, 3, 4], [2, 2])
  b = RESHAPE([5, 6, 7], [3, 1])

  ans = ColConcat(a=a, b=b)
  CALL OK(ALL(SHAPE(ans) .EQ. [3, 3]), "two matrices: shape")
  CALL OK(ALL(ans .EQ. RESHAPE([1, 2, 0, 3, 4, 0, 5, 6, 7], [3, 3])), &
          "two matrices: values")

  ans = ColConcat(a=b, b=a)
  CALL OK(ALL(SHAPE(ans) .EQ. [3, 3]), "two matrices, swapped: shape")
  CALL OK(ALL(ans .EQ. RESHAPE([5, 6, 7, 1, 2, 0, 3, 4, 0], [3, 3])), &
          "two matrices, swapped: values")
END BLOCK

! Test 5: real matrix and real vector, in both orders
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  REAL(DFP) :: a(2, 1), b(2)
  a(:, 1) = [1.0_DFP, 2.0_DFP]
  b = [3.0_DFP, 4.0_DFP]

  ans = ColConcat(a=a, b=b)
  CALL OK(ALL(SHAPE(ans) .EQ. [2, 2]), "real matrix, vector: shape")
  CALL OK(ALL(ABS(ans(:, 1) - a(:, 1)) .LT. tol), &
          "real matrix, vector: first column")
  CALL OK(ALL(ABS(ans(:, 2) - b) .LT. tol), &
          "real matrix, vector: last column")

  ans = ColConcat(a=b, b=a)
  CALL OK(ALL(SHAPE(ans) .EQ. [2, 2]), "real vector, matrix: shape")
  CALL OK(ALL(ABS(ans(:, 1) - b) .LT. tol), &
          "real vector, matrix: first column")
  CALL OK(ALL(ABS(ans(:, 2) - a(:, 1)) .LT. tol), &
          "real vector, matrix: last column")
END BLOCK

! Test 6: two real matrices
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  REAL(DFP) :: a(1, 2), b(1, 1)
  a(1, :) = [1.0_DFP, 2.0_DFP]
  b(1, 1) = 3.0_DFP

  ans = ColConcat(a=a, b=b)
  CALL OK(ALL(SHAPE(ans) .EQ. [1, 3]), "two real matrices: shape")
  CALL OK(ALL(ABS(ans(1, :) - [1.0_DFP, 2.0_DFP, 3.0_DFP]) .LT. tol), &
          "two real matrices: values")
END BLOCK
END PROGRAM main
