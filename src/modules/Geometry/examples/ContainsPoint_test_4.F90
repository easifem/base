!> author: Vikas Sharma, Ph.D.
! date: 2026-12-25
! summary: ContainsPoint for high-order elements
!
! Description:
!   A high-order element is a ReferenceElement_, so ContainsPoint finds the
!   shape from the name of the element. The test uses unit elements of
!   order 2.

PROGRAM main
USE BaseType, ONLY: ReferenceElement_
USE BaseType, ONLY: ReferenceLine_
USE BaseType, ONLY: ReferenceQuadrangle_
USE BaseType, ONLY: ReferenceTetrahedron_
USE BaseType, ONLY: ReferenceTriangle_
USE BaseType, ONLY: TypeInterpolationOpt
USE GlobalData, ONLY: DFP
USE ReferenceElement_Method, ONLY: ContainsPoint
USE ReferenceLine_Method, ONLY: HighOrderElement_Line
USE ReferenceLine_Method, ONLY: ReferenceLine
USE ReferenceQuadrangle_Method, ONLY: HighOrderElement_Quadrangle
USE ReferenceQuadrangle_Method, ONLY: ReferenceQuadrangle
USE ReferenceTetrahedron_Method, ONLY: HighOrderElement_Tetrahedron
USE ReferenceTetrahedron_Method, ONLY: ReferenceTetrahedron
USE ReferenceTriangle_Method, ONLY: HighOrderElement_Triangle
USE ReferenceTriangle_Method, ONLY: ReferenceTriangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: line with 3 nodes
BLOCK
  TYPE(ReferenceLine_) :: ref
  TYPE(ReferenceElement_) :: high
  ref = ReferenceLine(nsd=1, domainName="UNIT")
  CALL HighOrderElement_Line(refelem=ref, order=2, obj=high, &
                             ipType=TypeInterpolationOpt%Equidistance)
  CALL OK(SIZE(high%xij, 2) .EQ. 3, "line: 3 nodes")
  CALL OK(ContainsPoint(high, high%xij, [0.8_DFP]), "line: inside")
  CALL OK(.NOT. ContainsPoint(high, high%xij, [1.1_DFP]), "line: outside")
END BLOCK

! Test 2: triangle with 6 nodes
BLOCK
  TYPE(ReferenceTriangle_) :: ref
  TYPE(ReferenceElement_) :: high
  ref = ReferenceTriangle(nsd=2, domainName="UNIT")
  CALL HighOrderElement_Triangle(refelem=ref, order=2, obj=high, &
                                 ipType=TypeInterpolationOpt%Equidistance)
  CALL OK(SIZE(high%xij, 2) .EQ. 6, "triangle: 6 nodes")
  CALL OK(ContainsPoint(high, high%xij, [0.1_DFP, 0.8_DFP]), &
          "triangle: inside")
  CALL OK(.NOT. ContainsPoint(high, high%xij, [0.6_DFP, 0.6_DFP]), &
          "triangle: outside")
END BLOCK

! Test 3: quadrangle with 9 nodes
BLOCK
  TYPE(ReferenceQuadrangle_) :: ref
  TYPE(ReferenceElement_) :: high
  ref = ReferenceQuadrangle(nsd=2, domainName="UNIT")
  CALL HighOrderElement_Quadrangle(refelem=ref, order=2, obj=high, &
                                 ipType=TypeInterpolationOpt%Equidistance)
  CALL OK(SIZE(high%xij, 2) .EQ. 9, "quadrangle: 9 nodes")
  CALL OK(ContainsPoint(high, high%xij, [0.1_DFP, 0.9_DFP]), &
          "quadrangle: inside")
  CALL OK(.NOT. ContainsPoint(high, high%xij, [0.5_DFP, 1.1_DFP]), &
          "quadrangle: outside")
END BLOCK

! Test 4: tetrahedron with 10 nodes
BLOCK
  TYPE(ReferenceTetrahedron_) :: ref
  TYPE(ReferenceElement_) :: high
  ref = ReferenceTetrahedron(nsd=3, domainName="UNIT")
  CALL HighOrderElement_Tetrahedron(refelem=ref, order=2, obj=high, &
                                 ipType=TypeInterpolationOpt%Equidistance)
  CALL OK(SIZE(high%xij, 2) .EQ. 10, "tetrahedron: 10 nodes")
  CALL OK(ContainsPoint(high, high%xij, [0.1_DFP, 0.1_DFP, 0.7_DFP]), &
          "tetrahedron: inside")
  CALL OK(.NOT. ContainsPoint(high, high%xij, &
                              [0.4_DFP, 0.4_DFP, 0.4_DFP]), &
          "tetrahedron: outside")
END BLOCK

END PROGRAM main
