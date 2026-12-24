!> author: Vikas Sharma, Ph. D.
! date: 2026-12-25
! summary: InitiateFacetQuadrature with reused objects
!
! Description:
!   The same `obj` and `facetQuad` are used for all faces of a quadrangle
!   and a triangle, in 2D and 3D, with more and then fewer points. The
!   results must be the same as with new objects, and the weights must sum
!   to 2, the length of the biunit line.

PROGRAM main
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Quadrangle4
USE GlobalData, ONLY: Triangle3
USE QuadraturePoint_Method, ONLY: InitiateFacetQuadrature
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
INTEGER(I4B), PARAMETER :: nips(5) = [2, 5, 1, 4, 3]
TYPE(QuadraturePoint_) :: obj, facetQuad
REAL(DFP) :: xij(3, 4)
INTEGER(I4B) :: ii, nsd, iface
LOGICAL :: isok(4)

! quadrangle in 3D; the first three vertices are the triangle
xij(:, 1) = [0.0_DFP, 0.0_DFP, 1.0_DFP]
xij(:, 2) = [2.0_DFP, 0.0_DFP, 2.0_DFP]
xij(:, 3) = [2.0_DFP, 1.0_DFP, 3.0_DFP]
xij(:, 4) = [0.0_DFP, 1.0_DFP, 4.0_DFP]

DO nsd = 3, 2, -1
  isok = .TRUE.
  DO ii = 1, SIZE(nips)
    DO iface = 1, 4
      CALL Check(Quadrangle4, 4_I4B)
      IF (iface .LE. 3) CALL Check(Triangle3, 3_I4B)
    END DO
  END DO
  CALL OK(isok(1), "sizes of obj and facetQuad")
  CALL OK(isok(2), "obj: same as a new object")
  CALL OK(isok(3), "facetQuad: same as a new object")
  CALL OK(isok(4), "weights sum to 2")
END DO

CONTAINS

!> Compares the reused objects with new objects
SUBROUTINE Check(elemType, nns)
  INTEGER(I4B), INTENT(IN) :: elemType
  !! element type
  INTEGER(I4B), INTENT(IN) :: nns
  !! number of vertices
  TYPE(QuadraturePoint_) :: obj2, facetQuad2
  INTEGER(I4B) :: n

  n = nips(ii)
  CALL Get(obj, facetQuad, elemType, nns)
  CALL Get(obj2, facetQuad2, elemType, nns)

  isok(1) = isok(1) .AND. obj%txi .EQ. nsd .AND. facetQuad%txi .EQ. 1 &
            .AND. ALL([obj%nrow, obj%ncol] .EQ. [nsd + 1, n]) &
            .AND. ALL([facetQuad%nrow, facetQuad%ncol] .EQ. [2, n])
  isok(2) = isok(2) .AND. ALL(obj%points(1:nsd + 1, 1:n) .EQ. &
                              obj2%points(1:nsd + 1, 1:n))
  isok(3) = isok(3) .AND. ALL(facetQuad%points(1:2, 1:n) .EQ. &
                              facetQuad2%points(1:2, 1:n))
  isok(4) = isok(4) &
            .AND. ABS(SUM(obj%points(nsd + 1, 1:n)) - 2.0_DFP) .LT. tol
END SUBROUTINE Check

!> Makes the rule for face `iface`
SUBROUTINE Get(cell, facet, elemType, nns)
  TYPE(QuadraturePoint_), INTENT(INOUT) :: cell
  !! points in the cell
  TYPE(QuadraturePoint_), INTENT(INOUT) :: facet
  !! points on the biunit line
  INTEGER(I4B), INTENT(IN) :: elemType
  !! element type
  INTEGER(I4B), INTENT(IN) :: nns
  !! number of vertices

  CALL InitiateFacetQuadrature(obj=cell, facetQuad=facet, &
                               localFaceNumber=iface, elemType=elemType, &
                               domainName="BIUNIT", nips=nips(ii:ii), &
                               quadratureType=qp%GaussLegendre, &
                               xij=xij(1:nsd, 1:nns))
END SUBROUTINE Get

END PROGRAM main
