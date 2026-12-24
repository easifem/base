!> author: Vikas Sharma, Ph. D.
! date: 2026-12-24
! summary: Hierarchical shape functions when the quadrature points have more
! coordinates than the element (a reference element given with 3 rows)

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: qpopt => TypeQuadratureOpt
USE BaseType, ONLY: QuadraturePoint_
USE ElemShapeData_Method, ONLY: HierarchicalElemShapeData
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Line2
USE GlobalData, ONLY: Quadrangle4
USE QuadraturePoint_Method, ONLY: GetXiDimension
USE QuadraturePoint_Method, ONLY: QP_Initiate => Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: order2(3, 4) = 2, orient(3, 4) = 1
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: lineCoord(3, 2) = RESHAPE([ &
                                    -1.0_DFP, 0.0_DFP, 0.0_DFP, &
                                    1.0_DFP, 0.0_DFP, 0.0_DFP], [3, 2])
REAL(DFP), PARAMETER :: quadCoord(3, 4) = RESHAPE([ &
                                    -1.0_DFP, -1.0_DFP, 0.0_DFP, &
                                    1.0_DFP, -1.0_DFP, 0.0_DFP, &
                                    1.0_DFP, 1.0_DFP, 0.0_DFP, &
                                    -1.0_DFP, 1.0_DFP, 0.0_DFP], [3, 4])

CALL Check(elemType=Line2, xidim=1_I4B, coord=lineCoord, &
           volume=2.0_DFP, msg="line: ")
CALL Check(elemType=Quadrangle4, xidim=2_I4B, coord=quadCoord, &
           volume=4.0_DFP, msg="quadrangle: ")

CONTAINS

! The same rule with `xidim` and with 3 coordinates must give the same data
SUBROUTINE Check(elemType, xidim, coord, volume, msg)
  INTEGER(I4B), INTENT(IN) :: elemType, xidim
  REAL(DFP), INTENT(IN) :: coord(:, :), volume
  CHARACTER(*), INTENT(IN) :: msg
  TYPE(ElemShapeData_) :: sd, sd3
  TYPE(QuadraturePoint_) :: quad, quad3

  CALL QP_Initiate(obj=quad, elemType=elemType, domainName="BIUNIT", &
                   nips=[3_I4B], quadratureType=qpopt%GaussLegendre, &
                   xij=coord(1:xidim, :))
  CALL QP_Initiate(obj=quad3, elemType=elemType, domainName="BIUNIT", &
                   nips=[3_I4B], quadratureType=qpopt%GaussLegendre, &
                   xij=coord)
  CALL OK(GetXiDimension(quad) .EQ. xidim .AND. &
          GetXiDimension(quad3) .EQ. 3, msg//"number of coordinates")

  CALL HierarchicalElemShapeData(obj=sd, quad=quad, nsd=xidim, &
                                 xidim=xidim, elemType=elemType, &
                                 refelemCoord=coord(1:xidim, :), &
                                 domainName="BIUNIT", &
                                 cellOrder=[2_I4B, 2_I4B, 2_I4B], &
                                 faceOrder=order2, edgeOrder=order2(1, :), &
                                 cellOrient=[1_I4B, 1_I4B, 1_I4B], &
                                 faceOrient=orient, edgeOrient=orient(1, :))
  CALL HierarchicalElemShapeData(obj=sd3, quad=quad3, nsd=xidim, &
                                 xidim=xidim, elemType=elemType, &
                                 refelemCoord=coord(1:xidim, :), &
                                 domainName="BIUNIT", &
                                 cellOrder=[2_I4B, 2_I4B, 2_I4B], &
                                 faceOrder=order2, edgeOrder=order2(1, :), &
                                 cellOrient=[1_I4B, 1_I4B, 1_I4B], &
                                 faceOrient=orient, edgeOrient=orient(1, :))

  CALL OK(ABS(SUM(sd%ws) - volume) .LT. tol, msg//"sum of ws")
  CALL OK(ALL(ABS(sd3%ws - sd%ws) .LT. tol), msg//"same ws")
  CALL OK(ALL(ABS(sd3%N - sd%N) .LT. tol), msg//"same N")
  CALL OK(ALL(ABS(sd3%dNdXi - sd%dNdXi) .LT. tol), msg//"same dNdXi")
END SUBROUTINE Check

END PROGRAM main
