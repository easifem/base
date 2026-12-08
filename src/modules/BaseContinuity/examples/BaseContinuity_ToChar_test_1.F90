!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: Testing BaseContinuity_ToChar for all types

PROGRAM main
USE BaseContinuity_Method, ONLY: BaseContinuity_FromString
USE BaseContinuity_Method, ONLY: BaseContinuity_ToChar
USE BaseType, ONLY: BaseContinuity_
USE BaseType, ONLY: DG_
USE BaseType, ONLY: H1_
USE BaseType, ONLY: HCURL_
USE BaseType, ONLY: HDIV_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(H1_) :: h1
TYPE(HDIV_) :: hdiv
TYPE(HCURL_) :: hcurl
TYPE(DG_) :: dg

! Test 1: mixed case names
CALL OK(BaseContinuity_ToChar(h1) .EQ. "H1", "ToChar: H1")
CALL OK(BaseContinuity_ToChar(hdiv) .EQ. "HDiv", "ToChar: HDiv")
CALL OK(BaseContinuity_ToChar(hcurl) .EQ. "HCurl", "ToChar: HCurl")
CALL OK(BaseContinuity_ToChar(dg) .EQ. "DG", "ToChar: DG")

! Test 2: upper case names
CALL OK(BaseContinuity_ToChar(hdiv, isUpper=.TRUE.) .EQ. "HDIV", &
        "ToChar: HDIV, isUpper")
CALL OK(BaseContinuity_ToChar(hcurl, isUpper=.TRUE.) .EQ. "HCURL", &
        "ToChar: HCURL, isUpper")
CALL OK(BaseContinuity_ToChar(h1, isUpper=.TRUE.) .EQ. "H1", &
        "ToChar: H1, isUpper")

! Test 3: the result has no trailing blanks
CALL OK(LEN(BaseContinuity_ToChar(hcurl)) .EQ. 5, "ToChar: length")

! Test 4: the name can be read back
BLOCK
  CLASS(BaseContinuity_), ALLOCATABLE :: obj
  CALL BaseContinuity_FromString(obj, BaseContinuity_ToChar(hdiv))
  CALL OK(SAME_TYPE_AS(obj, hdiv), "ToChar: round trip")
END BLOCK

END PROGRAM main
