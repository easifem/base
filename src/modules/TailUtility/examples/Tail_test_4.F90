!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: TAIL of empty input and of array sections with a stride

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE TailUtility, ONLY: TAIL
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: an empty real vector gives an empty vector
BLOCK
  REAL(DFP) :: x(0)
  CALL OK(SIZE(TAIL(x)) .EQ. 0_I4B, "real: tail of an empty vector")
END BLOCK

! Test 2: an empty string gives an empty string
BLOCK
  CALL OK(LEN(TAIL("")) .EQ. 0_I4B, "string: length of an empty tail")
  CALL OK(LEN("["//TAIL("")//"]") .EQ. 2_I4B, &
          "string: an empty tail adds no character")
END BLOCK

! Test 3: integer array sections with a stride
BLOCK
  INTEGER(I4B) :: x(6)
  x = [1_I4B, 2_I4B, 3_I4B, 4_I4B, 5_I4B, 6_I4B]
  CALL OK(ALL(TAIL(x(1:6:2)) .EQ. [3_I4B, 5_I4B]), &
          "integer: tail of x(1:6:2)")
  CALL OK(ALL(TAIL(x(6:1:-1)) .EQ. &
              [5_I4B, 4_I4B, 3_I4B, 2_I4B, 1_I4B]), &
          "integer: tail of the reversed vector")
END BLOCK

! Test 4: a row of a real matrix is not contiguous
BLOCK
  REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
  REAL(DFP) :: a(2, 3)
  a(1, :) = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  a(2, :) = [4.0_DFP, 5.0_DFP, 6.0_DFP]
  CALL OK(ALL(ABS(TAIL(a(2, :)) - [5.0_DFP, 6.0_DFP]) .LE. tol), &
          "real: tail of a matrix row")
END BLOCK

END PROGRAM main
