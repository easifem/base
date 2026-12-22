!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Testing HighOrderElement_Pyramid for orders 1 and 2, and for
! cases that are not supported
!
! Test 5 prints error messages to stderr.

PROGRAM main
USE BaseType, ONLY: ReferenceElement_
USE BaseType, ONLY: ReferencePyramid_
USE BaseType, ONLY: ReferenceTopology_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Equidistance
USE GlobalData, ONLY: GaussLegendre
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Line3
USE GlobalData, ONLY: Point
USE GlobalData, ONLY: Pyramid14
USE GlobalData, ONLY: Pyramid5
USE GlobalData, ONLY: Quadrangle9
USE GlobalData, ONLY: Triangle6
USE ReferencePyramid_Method, ONLY: FacetTopology_Pyramid
USE ReferencePyramid_Method, ONLY: HighOrderElement_Pyramid
USE ReferencePyramid_Method, ONLY: ReferencePyramid
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(ReferencePyramid_) :: ref
TYPE(ReferenceElement_) :: high
INTEGER(I4B) :: ii

ref = ReferencePyramid(nsd=3_I4B)

! Test 1: order 1 gives back the same pyramid
CALL HighOrderElement_Pyramid(refelem=ref, order=1_I4B, obj=high, &
                              ipType=Equidistance)
CALL OK(high%name .EQ. Pyramid5 .AND. high%order .EQ. 1, "order 1: name")
CALL OK(ALL(high%entityCounts .EQ. ref%entityCounts), &
        "order 1: entity counts")
CALL OK(MAXVAL(ABS(high%xij - ref%xij)) .LT. tol, "order 1: nodes")
CALL OK(SameTopology(high%topology, ref%topology), "order 1: topology")

! Test 2: order 2 gives a pyramid with 14 nodes
CALL HighOrderElement_Pyramid(refelem=ref, order=2_I4B, obj=high, &
                              ipType=Equidistance)
CALL OK(high%name .EQ. Pyramid14 .AND. high%order .EQ. 2, "order 2: name")
CALL OK(ALL(high%entityCounts .EQ. [14, 8, 5, 1]), "order 2: entity counts")
CALL OK(ALL(SHAPE(high%xij) .EQ. [3, 14]), "order 2: 14 nodes")
CALL OK(high%nsd .EQ. 3 .AND. high%xiDimension .EQ. 3, "order 2: dimension")
CALL OK(TRIM(high%domainName) .EQ. "UNIT", "order 2: domain name")
CALL OK(high%interpolationPointType .EQ. Equidistance, &
        "order 2: interpolation point type")
CALL OK(ASSOCIATED(high%highOrderElement), "order 2: highOrderElement")
CALL OK(ALL(high%topology(1:14)%name .EQ. Point) &
        .AND. ALL(high%topology(15:22)%name .EQ. Line3) &
        .AND. high%topology(23)%name .EQ. Quadrangle9 &
        .AND. ALL(high%topology(24:27)%name .EQ. Triangle6) &
        .AND. high%topology(28)%name .EQ. Pyramid14, &
        "order 2: topology names")
CALL OK(ALL(high%topology(28)%nptrs .EQ. [(ii, ii=1, 14)]), &
        "order 2: cell nodes")
CALL CheckGeometry("order 2, unit pyramid")

! Test 3: the faces are those of FacetTopology_Pyramid
BLOCK
  TYPE(ReferenceTopology_) :: topo(5)
  CALL FacetTopology_Pyramid(elemType=Pyramid14, nptrs=[(ii, ii=1, 14)], &
                             ans=topo)
  CALL OK(SameTopology(high%topology(23:27), topo), "order 2: faces")
END BLOCK

! Test 4: a general pyramid, through the pointer of the element
BLOCK
  REAL(DFP) :: xij(3, 5)
  xij(:, 1) = [1.0_DFP, 1.0_DFP, 0.0_DFP]
  xij(:, 2) = [3.0_DFP, 1.5_DFP, 0.0_DFP]
  xij(:, 3) = [3.5_DFP, 4.0_DFP, 0.5_DFP]
  xij(:, 4) = [1.0_DFP, 5.0_DFP, 1.0_DFP]
  xij(:, 5) = [2.0_DFP, 2.0_DFP, 6.0_DFP]
  ref = ReferencePyramid(nsd=3_I4B, xij=xij)
  CALL ref%highOrderElement(order=2_I4B, highOrderobj=high, &
                            ipType=Equidistance)
  CALL OK(TRIM(high%domainName) .EQ. "GENERAL", "general pyramid: domain")
  CALL OK(MAXVAL(ABS(high%xij(:, 1:5) - xij)) .LT. tol, &
          "general pyramid: vertices")
  CALL CheckGeometry("general pyramid")
END BLOCK

! Test 5: an order without an element type, and a point type without points
CALL HighOrderElement_Pyramid(refelem=ref, order=3_I4B, obj=high, &
                              ipType=Equidistance)
CALL CheckEmpty("order 3")
CALL HighOrderElement_Pyramid(refelem=ref, order=2_I4B, obj=high, &
                              ipType=GaussLegendre)
CALL CheckEmpty("GaussLegendre")

CONTAINS

SUBROUTINE CheckEmpty(name)
  CHARACTER(*), INTENT(IN) :: name
  !! name of the test
  CALL OK(high%name .EQ. 0 .AND. .NOT. ALLOCATED(high%xij) .AND. &
          .NOT. ALLOCATED(high%topology), name//": obj is empty")
END SUBROUTINE CheckEmpty

FUNCTION SameTopology(a, b) RESULT(ans)
  TYPE(ReferenceTopology_), INTENT(IN) :: a(:), b(:)
  !! topologies to compare
  LOGICAL :: ans
  !! true if the names and the nodes are the same
  INTEGER(I4B) :: jj

  ans = SIZE(a) .EQ. SIZE(b)
  IF (.NOT. ans) RETURN
  DO jj = 1, SIZE(a)
    ans = ans .AND. a(jj)%name .EQ. b(jj)%name &
          .AND. SIZE(a(jj)%nptrs) .EQ. SIZE(b(jj)%nptrs)
    IF (ans) ans = ALL(a(jj)%nptrs .EQ. b(jj)%nptrs)
  END DO
END FUNCTION SameTopology

! Each inner node of an edge or a face must lie at the centre of its
! vertices, because the order is 2
SUBROUTINE CheckGeometry(name)
  CHARACTER(*), INTENT(IN) :: name
  !! name of the test
  REAL(DFP) :: x(3)
  INTEGER(I4B) :: jj, kk, n
  LOGICAL :: isok

  isok = .TRUE.
  DO jj = 15, 22
    ASSOCIATE (con => high%topology(jj)%nptrs)
      x = 0.5_DFP * (high%xij(:, con(1)) + high%xij(:, con(2)))
      isok = isok .AND. ALL(ABS(high%xij(:, con(3)) - x) .LT. tol)
    END ASSOCIATE
  END DO
  CALL OK(isok, name//": edge nodes")

  isok = .TRUE.
  DO jj = 23, 27
    ASSOCIATE (con => high%topology(jj)%nptrs)
      n = MERGE(3, 4, high%topology(jj)%name .EQ. Triangle6)
      DO kk = 1, n
        x = 0.5_DFP * (high%xij(:, con(kk)) &
                       + high%xij(:, con(MOD(kk, n) + 1)))
        isok = isok .AND. ALL(ABS(high%xij(:, con(n + kk)) - x) .LT. tol)
      END DO
      IF (n .EQ. 4) THEN
        x = SUM(high%xij(:, con(1:4)), 2) / 4.0_DFP
        isok = isok .AND. ALL(ABS(high%xij(:, con(9)) - x) .LT. tol)
      END IF
    END ASSOCIATE
  END DO
  CALL OK(isok, name//": face nodes")
END SUBROUTINE CheckGeometry

END PROGRAM main
