!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing RefCoord_Pyramid and the default domain of Initiate

PROGRAM main
USE BaseType, ONLY: ReferencePyramid_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE ReferencePyramid_Method, ONLY: Initiate
USE ReferencePyramid_Method, ONLY: RefCoord_Pyramid
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: BIUNIT pyramid has the base [-1,1]^2 at z=0, apex (0,0,1)
BLOCK
  REAL(DFP) :: ans(3, 5), expected(3, 5)
  expected(:, 1) = [-1.0_DFP, -1.0_DFP, 0.0_DFP]
  expected(:, 2) = [1.0_DFP, -1.0_DFP, 0.0_DFP]
  expected(:, 3) = [1.0_DFP, 1.0_DFP, 0.0_DFP]
  expected(:, 4) = [-1.0_DFP, 1.0_DFP, 0.0_DFP]
  expected(:, 5) = [0.0_DFP, 0.0_DFP, 1.0_DFP]
  ans = RefCoord_Pyramid("BIUNIT")
  CALL OK(MAXVAL(ABS(ans - expected)) < 1.0E-12_DFP, &
          "RefCoord_Pyramid: BIUNIT")
END BLOCK

! Test 2: UNIT pyramid is not degenerate (apex above the base)
BLOCK
  REAL(DFP) :: ans(3, 5)
  ans = RefCoord_Pyramid("UNIT")
  CALL OK(ans(3, 5) > 0.0_DFP .AND. ALL(ans(3, 1:4) == 0.0_DFP), &
          "RefCoord_Pyramid: UNIT apex above base")
  CALL OK(MAXVAL(ans(1, 1:4)) > MINVAL(ans(1, 1:4)), &
          "RefCoord_Pyramid: UNIT base has nonzero size")
END BLOCK

! Test 3: Initiate with domainName stores RefCoord_Pyramid
BLOCK
  TYPE(ReferencePyramid_) :: obj
  CALL Initiate(obj=obj, nsd=3_I4B, domainName="biunit")
  CALL OK(obj%domainName == "BIUNIT", "Initiate: domainName upper case")
  CALL OK(MAXVAL(ABS(obj%xij - RefCoord_Pyramid("BIUNIT"))) &
          < 1.0E-12_DFP, "Initiate: BIUNIT coordinates")
END BLOCK
END PROGRAM main
