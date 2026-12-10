!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing that HighorderElement_Hexahedron stores the type of the
! interpolation points

PROGRAM main
USE BaseType, ONLY: ReferenceElement_
USE BaseType, ONLY: ReferenceHexahedron_
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE GlobalData, ONLY: I4B
USE ReferenceHexahedron_Method, ONLY: FacetElements_Hexahedron
USE ReferenceHexahedron_Method, ONLY: HighorderElement_Hexahedron
USE ReferenceHexahedron_Method, ONLY: ReferenceHexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(ReferenceHexahedron_) :: ref
TYPE(ReferenceElement_) :: high

ref = ReferenceHexahedron(nsd=3_I4B)
CALL HighorderElement_Hexahedron(refelem=ref, order=2_I4B, obj=high, &
                                 ipType=ipopt%GaussLegendreLobatto)

! Test 1: the element stores the type of its points
CALL OK(high%interpolationPointType .EQ. ipopt%GaussLegendreLobatto, &
        "element: GaussLegendreLobatto")

! Test 2: its facets get the same type
BLOCK
  TYPE(ReferenceElement_) :: facets(6)

  CALL FacetElements_Hexahedron(refelem=high, ans=facets)
  CALL OK(ALL(facets%interpolationPointType .EQ. &
              ipopt%GaussLegendreLobatto), &
          "facets: GaussLegendreLobatto")
END BLOCK

! Test 3: a second call replaces the type
CALL HighorderElement_Hexahedron(refelem=ref, order=2_I4B, obj=high, &
                                 ipType=ipopt%Equidistance)
CALL OK(high%interpolationPointType .EQ. ipopt%Equidistance, &
        "second call: Equidistance")

END PROGRAM main
