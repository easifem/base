!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: The layout changes the order of the nodes, not the nodes

PROGRAM main
USE Display_Method, ONLY: ToString
USE GlobalData, ONLY: BlythPozLegendre
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Equidistance
USE GlobalData, ONLY: GaussChebyshevLobatto
USE GlobalData, ONLY: GaussLegendreLobatto
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TetrahedronInterpolationUtility, ONLY: InterpolationPoint_Tetrahedron
IMPLICIT NONE

! From order 8 the inner layer of nodes has faces with interior nodes.
! These faces are not flat, except for equidistant nodes.
INTEGER(I4B) :: p

DO p = 4, 12
  CALL Check(p, Equidistance, "equidistance")
  CALL Check(p, GaussLegendreLobatto, "GLL")
  CALL Check(p, GaussChebyshevLobatto, "GCL")
  CALL Check(p, BlythPozLegendre, "BlythPozLegendre")
END DO

CONTAINS

SUBROUTINE Check(order, ipType, name)
  INTEGER(I4B), INTENT(IN) :: order
  !! order of the element
  INTEGER(I4B), INTENT(IN) :: ipType
  !! type of interpolation points
  CHARACTER(*), INTENT(IN) :: name
  !! name of the point family

  REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
  REAL(DFP), ALLOCATABLE :: a(:, :), b(:, :)
  INTEGER(I4B) :: ii, jj, n
  LOGICAL :: isok

  a = InterpolationPoint_Tetrahedron(order=order, ipType=ipType, &
                                     layout="VEFC")
  b = InterpolationPoint_Tetrahedron(order=order, ipType=ipType, &
                                     layout="INCREASING")
  isok = SIZE(a, 2) .EQ. SIZE(b, 2)
  DO ii = 1, SIZE(a, 2)
    n = 0
    DO jj = 1, SIZE(b, 2)
      IF (MAXVAL(ABS(a(:, ii) - b(:, jj))) .LT. tol) n = n + 1
    END DO
    isok = isok .AND. n .EQ. 1
  END DO

  CALL OK(isok, "order "//ToString(order)//", "//name// &
          ": VEFC and INCREASING have the same nodes")
END SUBROUTINE Check

END PROGRAM main
