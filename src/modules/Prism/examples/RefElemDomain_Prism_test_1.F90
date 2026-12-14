!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: RefElemDomain_Prism gives the reference prism of a basis family
!
! Unknown names give an empty string and print an error to stderr.

PROGRAM main
USE PrismInterpolationUtility, ONLY: RefElemDomain_Prism
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(String) :: ans

! Test 1: Lagrange, Serendipity and Hermit use the unit prism
ans = RefElemDomain_Prism(baseContinuity="H1", baseInterpol="Lagrange")
CALL OK(ans%chars() .EQ. "UNIT", "Lagrange: UNIT")
ans = RefElemDomain_Prism(baseContinuity="h1", &
                          baseInterpol="LagrangePolynomial")
CALL OK(ans%chars() .EQ. "UNIT", "LagrangePolynomial, lower case: UNIT")
ans = RefElemDomain_Prism(baseContinuity="H1", baseInterpol="Serendipity")
CALL OK(ans%chars() .EQ. "UNIT", "Serendipity: UNIT")

! Test 2: hierarchical and orthogonal bases use the biunit prism
ans = RefElemDomain_Prism(baseContinuity="H1", baseInterpol="Hierarchical")
CALL OK(ans%chars() .EQ. "BIUNIT", "Hierarchical: BIUNIT")
ans = RefElemDomain_Prism(baseContinuity="H1", baseInterpol="Heirarchy")
CALL OK(ans%chars() .EQ. "BIUNIT", "Heirarchy: BIUNIT")
ans = RefElemDomain_Prism(baseContinuity="H1", baseInterpol="Orthogonal")
CALL OK(ans%chars() .EQ. "BIUNIT", "Orthogonal: BIUNIT")

! Test 3: unknown names give an empty string
ans = RefElemDomain_Prism(baseContinuity="H1", baseInterpol="Foo")
CALL OK(ans%chars() .EQ. "", "unknown family: empty")
ans = RefElemDomain_Prism(baseContinuity="HDiv", baseInterpol="Lagrange")
CALL OK(ans%chars() .EQ. "", "unknown continuity: empty")

END PROGRAM main
