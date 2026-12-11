!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Initiate resets the old components of a used ReferencePoint_

PROGRAM main
USE BaseType, ONLY: ReferencePoint_
USE GlobalData, ONLY: Equidistance
USE GlobalData, ONLY: GaussLobatto
USE ReferencePoint_Method, ONLY: Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: the old domain name and interpolation point type are reset
BLOCK
  TYPE(ReferencePoint_) :: obj

  obj%domainName = "UNIT"
  obj%interpolationPointType = GaussLobatto
  CALL Initiate(obj=obj, nsd=3)
  CALL OK(TRIM(obj%domainName) .EQ. "GENERAL", "domainName is reset")
  CALL OK(obj%interpolationPointType .EQ. Equidistance, &
          "interpolationPointType is reset")
END BLOCK

END PROGRAM main
