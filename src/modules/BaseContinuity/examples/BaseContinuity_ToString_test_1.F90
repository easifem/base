!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing BaseContinuity_ToString with and without isUpper

PROGRAM main
USE BaseContinuity_Method, ONLY: BaseContinuity_FromString
USE BaseContinuity_Method, ONLY: BaseContinuity_ToString
USE BaseType, ONLY: BaseContinuity_
USE BaseType, ONLY: DG_
USE BaseType, ONLY: H1_
USE BaseType, ONLY: HCURL_
USE BaseType, ONLY: HDIV_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(H1_) :: h1
TYPE(HDIV_) :: hdiv
TYPE(HCURL_) :: hcurl
TYPE(DG_) :: dg
TYPE(String) :: astr

! Test 1: default spelling
astr = BaseContinuity_ToString(h1)
CALL OK(astr%chars() .EQ. "H1", "ToString: H1")

astr = BaseContinuity_ToString(hdiv)
CALL OK(astr%chars() .EQ. "HDiv", "ToString: HDiv")

astr = BaseContinuity_ToString(hcurl)
CALL OK(astr%chars() .EQ. "HCurl", "ToString: HCurl")

astr = BaseContinuity_ToString(dg)
CALL OK(astr%chars() .EQ. "DG", "ToString: DG")

! Test 2: upper case
astr = BaseContinuity_ToString(h1, isUpper=.TRUE.)
CALL OK(astr%chars() .EQ. "H1", "ToString: H1, isUpper")

astr = BaseContinuity_ToString(hdiv, isUpper=.TRUE.)
CALL OK(astr%chars() .EQ. "HDIV", "ToString: HDIV, isUpper")

astr = BaseContinuity_ToString(hcurl, isUpper=.TRUE.)
CALL OK(astr%chars() .EQ. "HCURL", "ToString: HCURL, isUpper")

astr = BaseContinuity_ToString(dg, isUpper=.TRUE.)
CALL OK(astr%chars() .EQ. "DG", "ToString: DG, isUpper")

! Test 3: isUpper=.FALSE. is the default
astr = BaseContinuity_ToString(hdiv, isUpper=.FALSE.)
CALL OK(astr%chars() .EQ. "HDiv", "ToString: isUpper is false")

! Test 4: the name can be read back
BLOCK
  CLASS(BaseContinuity_), ALLOCATABLE :: obj
  astr = BaseContinuity_ToString(hcurl)
  CALL BaseContinuity_FromString(obj, astr%chars())
  CALL OK(SAME_TYPE_AS(obj, hcurl), "ToString: round trip")
END BLOCK

END PROGRAM main
