!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: The .Append. operator for real vectors, chains and empty vectors

PROGRAM main
USE AppendUtility, ONLY: OPERATOR(.Append.)
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

! Test 1: real vector and real scalar
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:)
  ans = [1.0_DFP, 2.0_DFP] .Append. 3.0_DFP
  CALL OK(SIZE(ans) .EQ. 3, "real vector and scalar: size")
  CALL OK(ALL(ABS(ans - [1.0_DFP, 2.0_DFP, 3.0_DFP]) .LT. tol), &
          "real vector and scalar: values")
END BLOCK

! Test 2: two real vectors
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:)
  ans = [1.0_DFP] .Append. [2.0_DFP, 3.0_DFP]
  CALL OK(SIZE(ans) .EQ. 3, "two real vectors: size")
  CALL OK(ALL(ABS(ans - [1.0_DFP, 2.0_DFP, 3.0_DFP]) .LT. tol), &
          "two real vectors: values")
END BLOCK

! Test 3: the operator works in a chain, from left to right
BLOCK
  INTEGER(I4B), ALLOCATABLE :: ans(:)
  ans = [1] .Append. 2 .Append. [3, 4]
  CALL OK(SIZE(ans) .EQ. 4, "chain: size")
  CALL OK(ALL(ans .EQ. [1, 2, 3, 4]), "chain: values")
END BLOCK

! Test 4: empty int vectors
BLOCK
  INTEGER(I4B), ALLOCATABLE :: ans(:)
  INTEGER(I4B) :: noInt(0)
  ans = noInt.Append. 5
  CALL OK(SIZE(ans) .EQ. 1, "empty vector and scalar: size")
  CALL OK(ans(1) .EQ. 5, "empty vector and scalar: value")

  ans = noInt.Append.noInt
  CALL OK(SIZE(ans) .EQ. 0, "two empty vectors: size")
END BLOCK
END PROGRAM main
