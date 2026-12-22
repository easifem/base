!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing RefElemDomain_Triangle for HDiv, HCurl and DG bases
!
! Changes:
!
! - 2026-12-22: Hierarchical and Orthogonal bases give UNIT.

PROGRAM main
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE TriangleInterpolationUtility, ONLY: RefElemDomain_Triangle
IMPLICIT NONE

CHARACTER(5), PARAMETER :: names(3) = ["DG   ", "HDiv ", "HCurl"]
TYPE(String) :: ans
INTEGER :: ii

! Test 1: the basis family decides the domain, for every continuity
BLOCK
  DO ii = 1, SIZE(names)
    ans = RefElemDomain_Triangle(baseContinuity=TRIM(names(ii)), &
                                 baseInterpol="Lagrange")
    CALL OK(ans%chars() .EQ. "UNIT", &
            TRIM(names(ii))//" Lagrange is UNIT")

    ans = RefElemDomain_Triangle(baseContinuity=TRIM(names(ii)), &
                                 baseInterpol="Serendipity")
    CALL OK(ans%chars() .EQ. "UNIT", &
            TRIM(names(ii))//" Serendipity is UNIT")

    ans = RefElemDomain_Triangle(baseContinuity=TRIM(names(ii)), &
                                 baseInterpol="Hierarchical")
    CALL OK(ans%chars() .EQ. "UNIT", &
            TRIM(names(ii))//" Hierarchical is UNIT")

    ans = RefElemDomain_Triangle(baseContinuity=TRIM(names(ii)), &
                                 baseInterpol="Orthogonal")
    CALL OK(ans%chars() .EQ. "UNIT", &
            TRIM(names(ii))//" Orthogonal is UNIT")
  END DO
END BLOCK

! Test 2: the continuity is not case sensitive
BLOCK
  ans = RefElemDomain_Triangle(baseContinuity="hdiv", &
                               baseInterpol="lagrange")
  CALL OK(ans%chars() .EQ. "UNIT", "hdiv lagrange is UNIT")
END BLOCK

END PROGRAM main
