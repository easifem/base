!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: RefElemDomain_Prism returns an empty string
!
! An error message goes to stderr.

PROGRAM main
USE PrismInterpolationUtility, ONLY: RefElemDomain_Prism
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(String) :: ans

ans = RefElemDomain_Prism(baseContinuity="H1", baseInterpol="Lagrange")
CALL OK(ans%chars() .EQ. "", "the domain name is empty")

END PROGRAM main
