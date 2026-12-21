!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Testing HighOrderElement_Prism for orders 1 and 2, and for an
! order that is not supported

PROGRAM main
USE BaseType, ONLY: ReferenceElement_
USE BaseType, ONLY: ReferencePrism_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Equidistance
USE GlobalData, ONLY: GaussLegendreLobatto
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Line3
USE GlobalData, ONLY: Point
USE GlobalData, ONLY: Prism18
USE GlobalData, ONLY: Prism6
USE GlobalData, ONLY: Quadrangle9
USE GlobalData, ONLY: Triangle6
USE ReferencePrism_Method, ONLY: FacetElements_Prism
USE ReferencePrism_Method, ONLY: HighOrderElement_Prism
USE ReferencePrism_Method, ONLY: ReferencePrism
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(ReferencePrism_) :: ref
TYPE(ReferenceElement_) :: high
INTEGER(I4B) :: ii

ref = ReferencePrism(nsd=3_I4B)

! Test 1: order 1 gives back the same prism
CALL HighOrderElement_Prism(refelem=ref, order=1_I4B, obj=high, &
                            ipType=Equidistance)
CALL OK(high%name .EQ. Prism6 .AND. high%order .EQ. 1, "order 1: name")
CALL OK(ALL(high%entityCounts .EQ. ref%entityCounts), &
        "order 1: entity counts")
CALL OK(MAXVAL(ABS(high%xij - ref%xij)) .LT. tol, "order 1: nodes")
BLOCK
  LOGICAL :: isok
  isok = SIZE(high%topology) .EQ. SIZE(ref%topology)
  DO ii = 1, SIZE(ref%topology)
    isok = isok .AND. high%topology(ii)%name .EQ. ref%topology(ii)%name &
           .AND. ALL(high%topology(ii)%nptrs .EQ. ref%topology(ii)%nptrs)
  END DO
  CALL OK(isok, "order 1: topology")
END BLOCK

! Test 2: order 2 gives a prism with 18 nodes
CALL HighOrderElement_Prism(refelem=ref, order=2_I4B, obj=high, &
                            ipType=GaussLegendreLobatto)
CALL OK(high%name .EQ. Prism18 .AND. high%order .EQ. 2, "order 2: name")
CALL OK(ALL(high%entityCounts .EQ. [18, 9, 5, 1]), "order 2: entity counts")
CALL OK(ALL(SHAPE(high%xij) .EQ. [3, 18]), "order 2: 18 nodes")
CALL OK(high%nsd .EQ. 3 .AND. high%xiDimension .EQ. 3, "order 2: dimension")
CALL OK(TRIM(high%domainName) .EQ. "UNIT", "order 2: domain name")
CALL OK(high%interpolationPointType .EQ. GaussLegendreLobatto, &
        "order 2: interpolation point type")
CALL OK(ASSOCIATED(high%highOrderElement), "order 2: highOrderElement")
CALL OK(ALL(high%topology(1:18)%name .EQ. Point) &
        .AND. ALL(high%topology(19:27)%name .EQ. Line3) &
        .AND. ALL(high%topology(28:32)%name .EQ. [Triangle6, Quadrangle9, &
                                  Quadrangle9, Quadrangle9, Triangle6]) &
        .AND. high%topology(33)%name .EQ. Prism18, "order 2: topology names")
CALL OK(ALL(high%topology(33)%nptrs .EQ. [(ii, ii=1, 18)]), &
        "order 2: cell nodes")
CALL CheckGeometry("order 2, unit prism")

! Test 3: a general prism, through the pointer of the element
BLOCK
  REAL(DFP) :: xij(3, 6)
  xij(:, 1) = [1.0_DFP, 1.0_DFP, 0.0_DFP]
  xij(:, 2) = [3.0_DFP, 1.5_DFP, 0.0_DFP]
  xij(:, 3) = [1.0_DFP, 5.0_DFP, 1.0_DFP]
  DO ii = 1, 3
    xij(:, ii + 3) = xij(:, ii) + [0.5_DFP, 0.0_DFP, 4.0_DFP]
  END DO
  ref = ReferencePrism(nsd=3_I4B, xij=xij)
  CALL ref%highOrderElement(order=2_I4B, highOrderobj=high, &
                            ipType=Equidistance)
  CALL OK(TRIM(high%domainName) .EQ. "GENERAL", "general prism: domain")
  CALL OK(high%interpolationPointType .EQ. Equidistance, &
          "general prism: the second call replaces the point type")
  CALL OK(MAXVAL(ABS(high%xij(:, 1:6) - xij)) .LT. tol, &
          "general prism: vertices")
  CALL CheckGeometry("general prism")
END BLOCK

! Test 4: the facet elements of the new prism
BLOCK
  TYPE(ReferenceElement_) :: facets(5)
  CALL FacetElements_Prism(refelem=high, ans=facets)
  CALL OK(ALL(facets%name .EQ. [Triangle6, Quadrangle9, Quadrangle9, &
                                Quadrangle9, Triangle6]), "facet elements")
END BLOCK

! Test 5: base has no element type for order 3. The routine prints an
! error, and obj is empty.
CALL HighOrderElement_Prism(refelem=ref, order=3_I4B, obj=high, &
                            ipType=Equidistance)
CALL OK(high%name .EQ. 0, "order 3: name is 0")
CALL OK(.NOT. ALLOCATED(high%xij) .AND. .NOT. ALLOCATED(high%topology), &
        "order 3: obj is empty")

CONTAINS

! Each inner node of an edge or a face must lie at the centre of its
! vertices, because the order is 2
SUBROUTINE CheckGeometry(name)
  CHARACTER(*), INTENT(IN) :: name
  !! name of the test
  REAL(DFP) :: x(3)
  INTEGER(I4B) :: jj, kk, n
  LOGICAL :: isok

  isok = .TRUE.
  DO jj = 19, 27
    ASSOCIATE (con => high%topology(jj)%nptrs)
      x = 0.5_DFP * (high%xij(:, con(1)) + high%xij(:, con(2)))
      isok = isok .AND. ALL(ABS(high%xij(:, con(3)) - x) .LT. tol)
    END ASSOCIATE
  END DO
  CALL OK(isok, name//": edge nodes")

  isok = .TRUE.
  DO jj = 28, 32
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
