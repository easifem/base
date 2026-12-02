!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: The .ColConcat. operator for vectors and matrices

PROGRAM main
USE AppendUtility, ONLY: ColConcat
USE AppendUtility, ONLY: OPERATOR(.ColConcat.)
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), ALLOCATABLE :: ans(:, :)
INTEGER(I4B) :: mat(2, 2), noInt(0)

mat = RESHAPE([1, 2, 3, 4], [2, 2])

! Test 1: two vectors
BLOCK
  ans = [1, 2] .ColConcat. [3, 4]
  CALL OK(ALL(SHAPE(ans) .EQ. [2, 2]), "two vectors: shape")
  CALL OK(ALL(ans .EQ. RESHAPE([1, 2, 3, 4], [2, 2])), &
          "two vectors: values")
END BLOCK

! Test 2: matrix and vector
BLOCK
  ans = mat.ColConcat. [5, 6]
  CALL OK(ALL(SHAPE(ans) .EQ. [2, 3]), "matrix and vector: shape")
  CALL OK(ALL(ans .EQ. RESHAPE([1, 2, 3, 4, 5, 6], [2, 3])), &
          "matrix and vector: values")
END BLOCK

! Test 3: vector and matrix
BLOCK
  ans = [5, 6] .ColConcat.mat
  CALL OK(ALL(SHAPE(ans) .EQ. [2, 3]), "vector and matrix: shape")
  CALL OK(ALL(ans .EQ. RESHAPE([5, 6, 1, 2, 3, 4], [2, 3])), &
          "vector and matrix: values")
END BLOCK

! Test 4: two matrices
BLOCK
  ans = mat.ColConcat.mat
  CALL OK(ALL(SHAPE(ans) .EQ. [2, 4]), "two matrices: shape")
  CALL OK(ALL(ans .EQ. RESHAPE([1, 2, 3, 4, 1, 2, 3, 4], [2, 4])), &
          "two matrices: values")
END BLOCK

! Test 5: empty vectors
BLOCK
  ans = ColConcat(a=noInt, b=[1, 2])
  CALL OK(ALL(SHAPE(ans) .EQ. [2, 2]), "first vector empty: shape")
  CALL OK(ALL(ans .EQ. RESHAPE([0, 0, 1, 2], [2, 2])), &
          "first vector empty: values")

  ans = ColConcat(a=noInt, b=noInt)
  CALL OK(ALL(SHAPE(ans) .EQ. [0, 2]), "both vectors empty: shape")
END BLOCK
END PROGRAM main
