!> author: Vikas Sharma, Ph.D.
! date: 2026-12-25
! summary: ContainsPoint for a hexahedron, a prism and a pyramid
!
! Description:
!   Uses the unit elements, and the same elements with order 2. A
!   high-order element is a ReferenceElement_, so ContainsPoint finds the
!   shape from the name of the element.

PROGRAM main
USE BaseType, ONLY: ReferenceElement_
USE BaseType, ONLY: ReferenceHexahedron_
USE BaseType, ONLY: ReferencePrism_
USE BaseType, ONLY: ReferencePyramid_
USE BaseType, ONLY: TypeInterpolationOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE ReferenceElement_Method, ONLY: ContainsPoint
USE ReferenceHexahedron_Method, ONLY: HighOrderElement_Hexahedron
USE ReferenceHexahedron_Method, ONLY: RefCoord_Hexahedron
USE ReferenceHexahedron_Method, ONLY: ReferenceHexahedron
USE ReferencePrism_Method, ONLY: HighOrderElement_Prism
USE ReferencePrism_Method, ONLY: RefCoord_Prism
USE ReferencePrism_Method, ONLY: ReferencePrism
USE ReferencePyramid_Method, ONLY: HighOrderElement_Pyramid
USE ReferencePyramid_Method, ONLY: RefCoord_Pyramid
USE ReferencePyramid_Method, ONLY: ReferencePyramid
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: hexahedron, linear and with 27 nodes
BLOCK
  REAL(DFP), PARAMETER :: inside(3) = [0.1_DFP, 0.9_DFP, 0.7_DFP]
  REAL(DFP), PARAMETER :: outside(3) = [0.1_DFP, 0.9_DFP, 1.1_DFP]
  TYPE(ReferenceHexahedron_) :: ref
  TYPE(ReferenceElement_) :: high

  ref = ReferenceHexahedron(nsd=3_I4B, xij=RefCoord_Hexahedron("UNIT"))
  CALL OK(ContainsPoint(ref, ref%xij, inside), "hexahedron: inside")
  CALL OK(.NOT. ContainsPoint(ref, ref%xij, outside), "hexahedron: outside")

  CALL HighOrderElement_Hexahedron(refelem=ref, order=2_I4B, obj=high, &
                      ipType=TypeInterpolationOpt%Equidistance)
  CALL OK(SIZE(high%xij, 2) .EQ. 27, "hexahedron: 27 nodes")
  CALL OK(ContainsPoint(high, high%xij, inside), &
          "high-order hexahedron: inside")
  CALL OK(.NOT. ContainsPoint(high, high%xij, outside), &
          "high-order hexahedron: outside")
END BLOCK

! Test 2: prism, linear and with 18 nodes
BLOCK
  REAL(DFP), PARAMETER :: inside(3) = [0.1_DFP, 0.8_DFP, 0.7_DFP]
  REAL(DFP), PARAMETER :: outside(3) = [0.6_DFP, 0.6_DFP, 0.7_DFP]
  TYPE(ReferencePrism_) :: ref
  TYPE(ReferenceElement_) :: high

  ref = ReferencePrism(nsd=3_I4B, xij=RefCoord_Prism("UNIT"))
  CALL OK(ContainsPoint(ref, ref%xij, inside), "prism: inside")
  CALL OK(.NOT. ContainsPoint(ref, ref%xij, outside), "prism: outside")

  CALL HighOrderElement_Prism(refelem=ref, order=2_I4B, obj=high, &
                      ipType=TypeInterpolationOpt%Equidistance)
  CALL OK(SIZE(high%xij, 2) .EQ. 18, "prism: 18 nodes")
  CALL OK(ContainsPoint(high, high%xij, inside), &
          "high-order prism: inside")
  CALL OK(.NOT. ContainsPoint(high, high%xij, outside), &
          "high-order prism: outside")
END BLOCK

! Test 3: pyramid, linear and with 14 nodes
BLOCK
  REAL(DFP), PARAMETER :: inside(3) = [0.5_DFP, 0.4_DFP, 0.7_DFP]
  REAL(DFP), PARAMETER :: outside(3) = [0.1_DFP, 0.5_DFP, 0.7_DFP]
  TYPE(ReferencePyramid_) :: ref
  TYPE(ReferenceElement_) :: high

  ref = ReferencePyramid(nsd=3_I4B, xij=RefCoord_Pyramid("UNIT"))
  CALL OK(ContainsPoint(ref, ref%xij, inside), "pyramid: inside")
  CALL OK(.NOT. ContainsPoint(ref, ref%xij, outside), "pyramid: outside")

  CALL HighOrderElement_Pyramid(refelem=ref, order=2_I4B, obj=high, &
                      ipType=TypeInterpolationOpt%Equidistance)
  CALL OK(SIZE(high%xij, 2) .EQ. 14, "pyramid: 14 nodes")
  CALL OK(ContainsPoint(high, high%xij, inside), &
          "high-order pyramid: inside")
  CALL OK(.NOT. ContainsPoint(high, high%xij, outside), &
          "high-order pyramid: outside")
END BLOCK

END PROGRAM main
