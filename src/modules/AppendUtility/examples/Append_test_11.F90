!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Append of three vectors with positional arguments

PROGRAM main
USE AppendUtility, ONLY: Append
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

! Test 1: int vectors, the result has the order of the arguments
BLOCK
  INTEGER(I4B), ALLOCATABLE :: d(:)
  CALL Append(d, [1], [2], [3])
  CALL OK(SIZE(d) .EQ. 3, "int: size")
  CALL OK(ALL(d .EQ. [1, 2, 3]), "int: values")

  CALL Append(d, [1, 2], [3], [4, 5, 6])
  CALL OK(SIZE(d) .EQ. 6, "int, different sizes: size")
  CALL OK(ALL(d .EQ. [1, 2, 3, 4, 5, 6]), "int, different sizes: values")
END BLOCK

! Test 2: real vectors
BLOCK
  REAL(DFP), ALLOCATABLE :: d(:)
  CALL Append(d, [1.0_DFP], [2.0_DFP], [3.0_DFP])
  CALL OK(SIZE(d) .EQ. 3, "real: size")
  CALL OK(ALL(ABS(d - [1.0_DFP, 2.0_DFP, 3.0_DFP]) .LT. tol), &
          "real: values")
END BLOCK
END PROGRAM main
