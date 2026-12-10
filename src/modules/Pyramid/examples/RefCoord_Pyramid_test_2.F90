!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing RefCoord_Pyramid and the domain name set by Initiate

PROGRAM main
USE BaseType, ONLY: ReferencePyramid_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE ReferencePyramid_Method, ONLY: Initiate
USE ReferencePyramid_Method, ONLY: RefCoord_Pyramid
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: unitxij(3, 5), biunitxij(3, 5)

unitxij(:, 1) = [0.0_DFP, 0.0_DFP, 0.0_DFP]
unitxij(:, 2) = [1.0_DFP, 0.0_DFP, 0.0_DFP]
unitxij(:, 3) = [1.0_DFP, 1.0_DFP, 0.0_DFP]
unitxij(:, 4) = [0.0_DFP, 1.0_DFP, 0.0_DFP]
unitxij(:, 5) = [0.5_DFP, 0.5_DFP, 1.0_DFP]

biunitxij(:, 1) = [-1.0_DFP, -1.0_DFP, 0.0_DFP]
biunitxij(:, 2) = [1.0_DFP, -1.0_DFP, 0.0_DFP]
biunitxij(:, 3) = [1.0_DFP, 1.0_DFP, 0.0_DFP]
biunitxij(:, 4) = [-1.0_DFP, 1.0_DFP, 0.0_DFP]
biunitxij(:, 5) = [0.0_DFP, 0.0_DFP, 1.0_DFP]

! Test 1: coordinates of the unit and biunit pyramids
BLOCK
  CALL OK(MAXVAL(ABS(RefCoord_Pyramid("UNIT") - unitxij)) < tol, &
          "RefCoord_Pyramid: UNIT")
  CALL OK(MAXVAL(ABS(RefCoord_Pyramid("BIUNIT") - biunitxij)) < tol, &
          "RefCoord_Pyramid: BIUNIT")
END BLOCK

! Test 2: lower case works, other names give the biunit pyramid
BLOCK
  CALL OK(MAXVAL(ABS(RefCoord_Pyramid("unit") - unitxij)) < tol, &
          "RefCoord_Pyramid: lower case name")
  CALL OK(MAXVAL(ABS(RefCoord_Pyramid("GENERAL") - biunitxij)) < tol, &
          "RefCoord_Pyramid: other name")
  CALL OK(MAXVAL(ABS(RefCoord_Pyramid("") - biunitxij)) < tol, &
          "RefCoord_Pyramid: empty name")
END BLOCK

! Test 3: Initiate finds the domain name from the given coordinates
BLOCK
  TYPE(ReferencePyramid_) :: obj
  REAL(DFP) :: xij(3, 5)

  CALL Initiate(obj=obj, nsd=3_I4B, xij=unitxij)
  CALL OK(obj%domainName == "UNIT", "Initiate: UNIT coordinates")

  CALL Initiate(obj=obj, nsd=3_I4B, xij=biunitxij)
  CALL OK(obj%domainName == "BIUNIT", "Initiate: BIUNIT coordinates")

  xij = 0.0_DFP
  CALL Initiate(obj=obj, nsd=3_I4B, xij=xij)
  CALL OK(obj%domainName == "GENERAL", "Initiate: zero coordinates")
END BLOCK

! Test 4: without coordinates Initiate makes the unit pyramid
BLOCK
  TYPE(ReferencePyramid_) :: obj

  CALL Initiate(obj=obj, nsd=3_I4B)
  CALL OK(obj%domainName == "UNIT", "Initiate: default domain name")
  CALL OK(MAXVAL(ABS(obj%xij - unitxij)) < tol, &
          "Initiate: default coordinates")
END BLOCK
END PROGRAM main
