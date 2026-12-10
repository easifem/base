!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing GetFaceConnectivity_Hexahedron for orders 1 to 4, the
! face nodes are the points of the quadrangle on the face

PROGRAM main
USE BaseType, ONLY: TypeInterpolationOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HexahedronInterpolationUtility, ONLY: InterpolationPoint_Hexahedron
USE QuadrangleInterpolationUtility, ONLY: InterpolationPoint_Quadrangle
USE ReferenceHexahedron_Method, ONLY: GetFaceConnectivity_Hexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

! Test 1: node numbers of each face for the orders 1 to 4
CALL TestOrder(1_I4B)
CALL TestOrder(2_I4B)
CALL TestOrder(3_I4B)
CALL TestOrder(4_I4B)

CONTAINS

SUBROUTINE TestOrder(order)
  INTEGER(I4B), INTENT(IN) :: order
  !! order of the hexahedron

  REAL(DFP), ALLOCATABLE :: xij(:, :), qij(:, :)
  REAL(DFP) :: x(3), n(4), err
  INTEGER(I4B) :: con((order + 1)**2, 6), nrow, ncol, iface, jj

  xij = InterpolationPoint_Hexahedron( &
        order=order, ipType=TypeInterpolationOpt%Equidistance, &
        layout="VEFC")
  qij = InterpolationPoint_Quadrangle( &
        order=order, ipType=TypeInterpolationOpt%Equidistance, &
        layout="VEFC")

  con = 0
  CALL GetFaceConnectivity_Hexahedron(con=con, order=order, nrow=nrow, &
                                      ncol=ncol)
  CALL OK(ALL([nrow, ncol] .EQ. [(order + 1)**2, 6]), &
          "nrow is (order + 1)**2 and ncol is 6")
  CALL OK(ALL(con .GE. 1), "all rows of con are filled")
  IF (ANY(con .LT. 1)) RETURN

  err = 0.0_DFP
  DO iface = 1, 6
    DO jj = 1, SIZE(con, 1)
      ! Shape functions of the four vertices of the face
      n(1) = 0.25_DFP * (1.0_DFP - qij(1, jj)) * (1.0_DFP - qij(2, jj))
      n(2) = 0.25_DFP * (1.0_DFP + qij(1, jj)) * (1.0_DFP - qij(2, jj))
      n(3) = 0.25_DFP * (1.0_DFP + qij(1, jj)) * (1.0_DFP + qij(2, jj))
      n(4) = 0.25_DFP * (1.0_DFP - qij(1, jj)) * (1.0_DFP + qij(2, jj))

      x = MATMUL(xij(:, con(1:4, iface)), n)
      err = MAX(err, MAXVAL(ABS(x - xij(:, con(jj, iface)))))
    END DO
  END DO
  CALL OK(err .LT. tol, "the nodes lie at the points of the face")
END SUBROUTINE TestOrder

END PROGRAM main
