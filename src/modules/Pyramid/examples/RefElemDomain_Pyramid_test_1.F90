!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: RefElemDomain_Pyramid gives the biunit pyramid for all bases
!
! Changes:
!
! - 2026-12-22: The name is BIUNIT, it was empty before.

PROGRAM main
USE GlobalData, ONLY: I4B
USE PyramidInterpolationUtility, ONLY: RefElemDomain_Pyramid
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: family(5) = [CHARACTER(11) :: &
                                        "Lagrange", "Serendipity", &
                                        "Hermit", "Hierarchy", "Orthogonal"]
TYPE(String) :: ans
INTEGER(I4B) :: ii

! Test 1: all basis families give the same domain
DO ii = 1, SIZE(family)
  ans = RefElemDomain_Pyramid(baseContinuity="H1", &
                              baseInterpol=TRIM(family(ii)))
  CALL OK(ans%chars() .EQ. "BIUNIT", TRIM(family(ii))//": BIUNIT")
END DO

END PROGRAM main
