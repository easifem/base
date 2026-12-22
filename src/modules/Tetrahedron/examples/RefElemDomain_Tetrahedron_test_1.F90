!> author: Vikas Sharma, Ph. D.
! date: 2026-12-22
! summary: Testing RefElemDomain_Tetrahedron for H1 basis families
!
! Every basis family uses the UNIT tetrahedron. An unknown family gives
! an error message.

PROGRAM main
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE TetrahedronInterpolationUtility, ONLY: RefElemDomain_Tetrahedron
IMPLICIT NONE

CHARACTER(12), PARAMETER :: names(5) = ["Lagrange    ", "Serendipity ", &
                                        "Hermit      ", "Hierarchy   ", &
                                        "Orthogonal  "]
TYPE(String) :: ans
INTEGER :: ii

! Test 1: every family gives UNIT
DO ii = 1, SIZE(names)
  ans = RefElemDomain_Tetrahedron(baseContinuity="H1", &
                                  baseInterpol=TRIM(names(ii)))
  CALL OK(ans%chars() .EQ. "UNIT", "H1 "//TRIM(names(ii))//" is UNIT")
END DO

! Test 2: the names are not case sensitive
ans = RefElemDomain_Tetrahedron(baseContinuity="h1", &
                                baseInterpol="hierarchicalpolynomial")
CALL OK(ans%chars() .EQ. "UNIT", "h1 hierarchicalpolynomial is UNIT")

END PROGRAM main
