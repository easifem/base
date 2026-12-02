!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Join rows of vectors and matrices with RowConcat

PROGRAM main
USE AppendUtility, ONLY: RowConcat
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

! Test 1: two real vectors, the shorter one gets zeros at the end
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  REAL(DFP) :: expected(2, 3)

  ans = RowConcat(a=[1.0_DFP, 2.0_DFP], b=[3.0_DFP, 4.0_DFP, 5.0_DFP])
  expected(1, :) = [1.0_DFP, 2.0_DFP, 0.0_DFP]
  expected(2, :) = [3.0_DFP, 4.0_DFP, 5.0_DFP]
  CALL OK(ALL(SHAPE(ans) .EQ. [2, 3]), "real vectors: shape")
  CALL OK(ALL(ABS(ans - expected) .LT. tol), "real vectors: values")
END BLOCK

! Test 2: int matrix and int vector
BLOCK
  INTEGER(I4B), ALLOCATABLE :: ans(:, :)
  INTEGER(I4B) :: a(2, 2)
  a = RESHAPE([1, 2, 4, 5], [2, 2])

  ! the vector is longer than the rows of the matrix
  ans = RowConcat(a=a, b=[3, 6, 7])
  CALL OK(ALL(SHAPE(ans) .EQ. [3, 3]), "matrix, long vector: shape")
  CALL OK(ALL(ans .EQ. RESHAPE([1, 2, 3, 4, 5, 6, 0, 0, 7], [3, 3])), &
          "matrix, long vector: values")

  ! the vector is shorter than the rows of the matrix
  ans = RowConcat(a=a, b=[3])
  CALL OK(ALL(SHAPE(ans) .EQ. [3, 2]), "matrix, short vector: shape")
  CALL OK(ALL(ans .EQ. RESHAPE([1, 2, 3, 4, 5, 0], [3, 2])), &
          "matrix, short vector: values")
END BLOCK

! Test 3: int vector and int matrix
BLOCK
  INTEGER(I4B), ALLOCATABLE :: ans(:, :)
  INTEGER(I4B) :: b(2, 2)
  b = RESHAPE([1, 2, 4, 5], [2, 2])

  ans = RowConcat(a=[3, 6, 7], b=b)
  CALL OK(ALL(SHAPE(ans) .EQ. [3, 3]), "long vector, matrix: shape")
  CALL OK(ALL(ans .EQ. RESHAPE([3, 1, 2, 6, 4, 5, 7, 0, 0], [3, 3])), &
          "long vector, matrix: values")
END BLOCK

! Test 4: two int matrices with different numbers of columns
BLOCK
  INTEGER(I4B), ALLOCATABLE :: ans(:, :)
  INTEGER(I4B) :: a(2, 2), b(1, 3)
  a = RESHAPE([1, 2, 3, 4], [2, 2])
  b = RESHAPE([5, 6, 7], [1, 3])

  ans = RowConcat(a=a, b=b)
  CALL OK(ALL(SHAPE(ans) .EQ. [3, 3]), "two matrices: shape")
  CALL OK(ALL(ans .EQ. RESHAPE([1, 2, 5, 3, 4, 6, 0, 0, 7], [3, 3])), &
          "two matrices: values")

  ans = RowConcat(a=b, b=a)
  CALL OK(ALL(SHAPE(ans) .EQ. [3, 3]), "two matrices, swapped: shape")
  CALL OK(ALL(ans .EQ. RESHAPE([5, 1, 2, 6, 3, 4, 7, 0, 0], [3, 3])), &
          "two matrices, swapped: values")
END BLOCK

! Test 5: real matrix and real vector, in both orders
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  REAL(DFP) :: a(1, 2), b(2)
  a(1, :) = [1.0_DFP, 2.0_DFP]
  b = [3.0_DFP, 4.0_DFP]

  ans = RowConcat(a=a, b=b)
  CALL OK(ALL(SHAPE(ans) .EQ. [2, 2]), "real matrix, vector: shape")
  CALL OK(ALL(ABS(ans(1, :) - a(1, :)) .LT. tol), &
          "real matrix, vector: first row")
  CALL OK(ALL(ABS(ans(2, :) - b) .LT. tol), &
          "real matrix, vector: last row")

  ans = RowConcat(a=b, b=a)
  CALL OK(ALL(SHAPE(ans) .EQ. [2, 2]), "real vector, matrix: shape")
  CALL OK(ALL(ABS(ans(1, :) - b) .LT. tol), &
          "real vector, matrix: first row")
  CALL OK(ALL(ABS(ans(2, :) - a(1, :)) .LT. tol), &
          "real vector, matrix: last row")
END BLOCK

! Test 6: two real matrices
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  REAL(DFP) :: a(2, 1), b(1, 1)
  a(:, 1) = [1.0_DFP, 2.0_DFP]
  b(1, 1) = 3.0_DFP

  ans = RowConcat(a=a, b=b)
  CALL OK(ALL(SHAPE(ans) .EQ. [3, 1]), "two real matrices: shape")
  CALL OK(ALL(ABS(ans(:, 1) - [1.0_DFP, 2.0_DFP, 3.0_DFP]) .LT. tol), &
          "two real matrices: values")
END BLOCK
END PROGRAM main
