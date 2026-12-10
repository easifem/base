!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing Initiate of a reference triangle by domain name

PROGRAM main
USE BaseType, ONLY: ReferenceTriangle_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE ReferenceTriangle_Method, ONLY: Initiate
USE ReferenceTriangle_Method, ONLY: RefCoord_Triangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(ReferenceTriangle_) :: obj
LOGICAL :: isok

! Test 1: BIUNIT, not case sensitive
BLOCK
  CALL Initiate(obj=obj, nsd=2_I4B, domainName="biunit")
  CALL OK(ALL(ABS(obj%xij - RefCoord_Triangle("BIUNIT")) .LT. tol), &
          "biunit: BIUNIT vertices")
END BLOCK

! Test 2: an unknown domain name gives the UNIT vertices
BLOCK
  CALL Initiate(obj=obj, nsd=2_I4B, domainName="GENERAL")
  isok = ALLOCATED(obj%xij)
  CALL OK(isok, "GENERAL: vertices are allocated")
  IF (isok) THEN
    CALL OK(ALL(ABS(obj%xij - RefCoord_Triangle("UNIT")) .LT. tol), &
            "GENERAL: UNIT vertices")
  END IF
END BLOCK

END PROGRAM main
