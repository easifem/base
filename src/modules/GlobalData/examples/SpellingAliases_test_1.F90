!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: Correct spellings and their old aliases in GlobalData
!
! The old misspelled names stay for old code. They must have the same
! value as the correctly spelled names.

PROGRAM main
USE GlobalData, ONLY: Feket
USE GlobalData, ONLY: Fekete
USE GlobalData, ONLY: FeketeQP
USE GlobalData, ONLY: FeketQP
USE GlobalData, ONLY: HermitePolynomial
USE GlobalData, ONLY: HermitPolynomial
USE GlobalData, ONLY: SkewSymNitsch
USE GlobalData, ONLY: SkewSymNitsche
USE GlobalData, ONLY: SymNitsche
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: Hermite polynomials
BLOCK
  CALL OK(HermitPolynomial .EQ. HermitePolynomial, "HermitPolynomial")
END BLOCK

! Test 2: Fekete nodes
BLOCK
  CALL OK(Feket .EQ. Fekete, "Feket")
  CALL OK(FeketQP .EQ. Fekete, "FeketQP")
  CALL OK(FeketeQP .EQ. Fekete, "FeketeQP")
END BLOCK

! Test 3: Nitsche formulations
BLOCK
  CALL OK(SkewSymNitsch .EQ. SkewSymNitsche, "SkewSymNitsch")
  CALL OK(SkewSymNitsche .NE. SymNitsche, "skew and symmetric differ")
END BLOCK

END PROGRAM main
