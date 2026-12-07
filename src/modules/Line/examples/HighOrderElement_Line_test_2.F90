!> author: Vikas Sharma, Ph.D.
! date: 2026-12-07
! summary: A second call of HighOrderElement_Line overwrites the element.

PROGRAM main
USE BaseType, ONLY: ReferenceElement_
USE BaseType, ONLY: ReferenceLine_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Equidistance
USE GlobalData, ONLY: Line4
USE GlobalData, ONLY: Point1
USE ReferenceLine_Method, ONLY: HighOrderElement_Line
USE ReferenceLine_Method, ONLY: ReferenceLine
USE Test_Method, ONLY: OK
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: third = 1.0_DFP / 3.0_DFP
TYPE(ReferenceLine_) :: ref
TYPE(ReferenceElement_) :: high

ref = ReferenceLine(nsd=1_I4B, domainName="BIUNIT")

! first order 2, then order 3 on the same element
CALL HighOrderElement_Line(refelem=ref, order=2_I4B, obj=high, &
                           ipType=Equidistance)
CALL HighOrderElement_Line(refelem=ref, order=3_I4B, obj=high, &
                           ipType=Equidistance)

! Test 1: the element is the cubic line
BLOCK
  CALL OK(high%order == 3, "Order is 3")
  CALL OK(high%name == Line4, "Element type is Line4")
  CALL OK(ALL(high%entityCounts == [4, 1, 0, 0]), "Four nodes, one edge")
END BLOCK

! Test 2: four nodes in VEFC order
BLOCK
  CALL OK(ALL(SHAPE(high%xij) == [1, 4]), "xij is 1 by 4")
  CALL OK(MAXVAL(ABS(high%xij(1, :) - &
                     [-1.0_DFP, 1.0_DFP, -third, third])) < tol, &
          "End points first, then the interior nodes")
END BLOCK

! Test 3: topology has one point per node and one line
BLOCK
  CALL OK(SIZE(high%topology) == 5, "Five topology entries")
  CALL OK(ALL(high%topology(1:4)%name == Point1), "Nodes are points")
  CALL OK(ALL(high%topology(5)%nptrs == [1, 2, 3, 4]), &
          "Line holds all nodes")
END BLOCK

END PROGRAM main
