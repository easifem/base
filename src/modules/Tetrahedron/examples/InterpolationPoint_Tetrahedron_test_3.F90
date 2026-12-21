!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Testing the face nodes of InterpolationPoint_Tetrahedron

PROGRAM main
USE Display_Method, ONLY: ToString
USE GlobalData, ONLY: BlythPozChebyshev
USE GlobalData, ONLY: BlythPozLegendre
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Equidistance
USE GlobalData, ONLY: GaussLegendreLobatto
USE GlobalData, ONLY: IsaacChebyshev
USE GlobalData, ONLY: IsaacLegendre
USE Test_Method, ONLY: OK
USE TetrahedronInterpolationUtility, ONLY: InterpolationPoint_Tetrahedron
USE TriangleInterpolationUtility, ONLY: InterpolationPoint_Triangle
IMPLICIT NONE

! In the VEFC layout the interior nodes of face f are numbered as the
! interior nodes of a triangle whose corners follow the mesh listing
! (1,3,2), (1,2,4), (1,4,3), (2,3,4) of GetFaceConnectivity_Tetrahedron.
! Orders 4 to 7 have interior face nodes; order 7 has two rings.
INTEGER(I4B) :: p

DO p = 4, 7
  CALL Check(p, Equidistance, "equidistance")
  CALL Check(p, GaussLegendreLobatto, "GLL")
  CALL Check(p, BlythPozLegendre, "BlythPozLegendre")
  CALL Check(p, BlythPozChebyshev, "BlythPozChebyshev")
  CALL Check(p, IsaacLegendre, "IsaacLegendre")
  CALL Check(p, IsaacChebyshev, "IsaacChebyshev")
END DO

CONTAINS

SUBROUTINE Check(order, ipType, name)
  INTEGER(I4B), INTENT(IN) :: order
  !! order of the element
  INTEGER(I4B), INTENT(IN) :: ipType
  !! type of interpolation points
  CHARACTER(*), INTENT(IN) :: name
  !! name of the point family

  INTEGER(I4B), PARAMETER :: corners(3, 4) = RESHAPE( &
                             [1, 3, 2, 1, 2, 4, 1, 4, 3, 2, 3, 4], [3, 4])
  REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
  REAL(DFP), ALLOCATABLE :: tet(:, :), tri(:, :)
  INTEGER(I4B) :: iface, nIn, a, b
  LOGICAL :: isok

  tet = InterpolationPoint_Tetrahedron(order=order, ipType=ipType, &
                                       layout="VEFC")
  nIn = (order - 1) * (order - 2) / 2
  isok = .TRUE.

  DO iface = 1, 4
    tri = InterpolationPoint_Triangle(order=order, ipType=ipType, &
                                      xij=tet(1:3, corners(:, iface)), &
                                      layout="VEFC")
    a = 4 + 6 * (order - 1) + (iface - 1) * nIn
    b = SIZE(tri, 2) - nIn
    isok = isok .AND. MAXVAL(ABS(tet(1:3, a + 1:a + nIn) &
                                 - tri(1:3, b + 1:b + nIn))) .LT. tol
  END DO

  CALL OK(isok, "order "//ToString(order)//", "//name// &
          ": face nodes follow the mesh listing")
END SUBROUTINE Check

END PROGRAM main
