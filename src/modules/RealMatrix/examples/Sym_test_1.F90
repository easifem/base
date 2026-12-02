!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing Sym, the symmetric part of a matrix

PROGRAM main
USE BaseType, ONLY: RealMatrix_
USE GlobalData, ONLY: DFP
USE RealMatrix_Method, ONLY: ASSIGNMENT(=)
USE RealMatrix_Method, ONLY: Initiate
USE RealMatrix_Method, ONLY: Sym
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP) :: a(2, 2), expected(2, 2)

! a = [1 2; 4 3], sym(a) = [1 3; 3 3]
a = RESHAPE([1.0_DFP, 4.0_DFP, 2.0_DFP, 3.0_DFP], [2, 2])
expected = RESHAPE([1.0_DFP, 3.0_DFP, 3.0_DFP, 3.0_DFP], [2, 2])

! Test 1: Sym of a RealMatrix_
BLOCK
  TYPE(RealMatrix_) :: obj, ans
  CALL Initiate(obj, a)
  ans = Sym(obj)
  CALL OK(ALL(ans%val .EQ. expected), "Sym: RealMatrix_")
END BLOCK

! Test 2: Sym of a 2D array
BLOCK
  CALL OK(ALL(Sym(a) .EQ. expected), "Sym: 2D array")
END BLOCK

! Test 3: Sym of a symmetric array is the array itself
BLOCK
  CALL OK(ALL(Sym(expected) .EQ. expected), "Sym: symmetric input")
END BLOCK

END PROGRAM main
