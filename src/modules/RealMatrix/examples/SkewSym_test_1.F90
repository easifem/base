!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing SkewSym, the skew-symmetric part of a matrix

PROGRAM main
USE BaseType, ONLY: RealMatrix_
USE GlobalData, ONLY: DFP
USE RealMatrix_Method, ONLY: ASSIGNMENT(=)
USE RealMatrix_Method, ONLY: Initiate
USE RealMatrix_Method, ONLY: SkewSym
USE RealMatrix_Method, ONLY: Sym
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP) :: a(2, 2), expected(2, 2)

! a = [1 2; 4 3], skewsym(a) = [0 -1; 1 0]
a = RESHAPE([1.0_DFP, 4.0_DFP, 2.0_DFP, 3.0_DFP], [2, 2])
expected = RESHAPE([0.0_DFP, 1.0_DFP, -1.0_DFP, 0.0_DFP], [2, 2])

! Test 1: SkewSym of a RealMatrix_
BLOCK
  TYPE(RealMatrix_) :: obj, ans
  CALL Initiate(obj, a)
  ans = SkewSym(obj)
  CALL OK(ALL(ans%val .EQ. expected), "SkewSym: RealMatrix_")
END BLOCK

! Test 2: SkewSym of a 2D array
BLOCK
  CALL OK(ALL(SkewSym(a) .EQ. expected), "SkewSym: 2D array")
END BLOCK

! Test 3: Sym(a) + SkewSym(a) = a
BLOCK
  CALL OK(ALL(Sym(a) + SkewSym(a) .EQ. a), "SkewSym: Sym + SkewSym = a")
END BLOCK

END PROGRAM main
