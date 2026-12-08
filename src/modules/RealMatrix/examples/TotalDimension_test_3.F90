!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Sym, SkewSym and MakeDiagonalCopies set total dimension to 2

PROGRAM main
USE BaseType, ONLY: RealMatrix_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealMatrix_Method, ONLY: Initiate
USE RealMatrix_Method, ONLY: MakeDiagonalCopies
USE RealMatrix_Method, ONLY: SkewSym
USE RealMatrix_Method, ONLY: Sym
USE RealMatrix_Method, ONLY: TotalDimension
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(RealMatrix_) :: a
REAL(DFP) :: val(2, 2)

val = RESHAPE([1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP], [2, 2])
CALL Initiate(a, val)

! Test 1: the result of Sym, used directly, has total dimension 2
CALL OK(TotalDimension(Sym(a)) .EQ. 2, "Sym: total dimension is 2")

! Test 2: the result of SkewSym, used directly, has total dimension 2
CALL OK(TotalDimension(SkewSym(a)) .EQ. 2, &
        "SkewSym: total dimension is 2")

! Test 3: MakeDiagonalCopies sets total dimension of the output to 2
BLOCK
  TYPE(RealMatrix_) :: to
  CALL MakeDiagonalCopies(from=a, to=to, ncopy=2_I4B)
  CALL OK(TotalDimension(to) .EQ. 2, &
          "MakeDiagonalCopies: total dimension is 2")
END BLOCK

END PROGRAM main
