!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Set the physical shape data of a line and its end points

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE ElemShapeData_Method, ONLY: Initiate
USE ElemShapeData_Method, ONLY: Set
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: line from x = 1 to x = 4, outward normals are -1 and +1
BLOCK
  REAL(DFP) :: xcell(1, 2)

  xcell = RESHAPE([1.0_DFP, 4.0_DFP], [1, 2])
  CALL Check(xcell, 1_I4B, [-1.0_DFP, 0.0_DFP, 0.0_DFP], "left end")
  CALL Check(xcell, 2_I4B, [1.0_DFP, 0.0_DFP, 0.0_DFP], "right end")
END BLOCK

! Test 2: nodes in reverse order, the normals still point outward
BLOCK
  REAL(DFP) :: xcell(1, 2)

  xcell = RESHAPE([4.0_DFP, 1.0_DFP], [1, 2])
  CALL Check(xcell, 1_I4B, [1.0_DFP, 0.0_DFP, 0.0_DFP], &
             "reversed, right end")
  CALL Check(xcell, 2_I4B, [-1.0_DFP, 0.0_DFP, 0.0_DFP], &
             "reversed, left end")
END BLOCK

! Test 3: line in 2D from (0, 0) to (3, 4), the normal is the tangent
BLOCK
  REAL(DFP) :: xcell(2, 2)

  xcell = RESHAPE([0.0_DFP, 0.0_DFP, 3.0_DFP, 4.0_DFP], [2, 2])
  CALL Check(xcell, 1_I4B, [-0.6_DFP, -0.8_DFP, 0.0_DFP], "2D, first end")
  CALL Check(xcell, 2_I4B, [0.6_DFP, 0.8_DFP, 0.0_DFP], "2D, second end")
END BLOCK

CONTAINS

! Set the data of a line cell and of its end point `node`
SUBROUTINE Check(xcell, node, normal, label)
  REAL(DFP), INTENT(IN) :: xcell(:, :)
  !! nodal coordinates of the line
  INTEGER(I4B), INTENT(IN) :: node
  !! local node number of the end point
  REAL(DFP), INTENT(IN) :: normal(3)
  !! expected normal
  CHARACTER(*), INTENT(IN) :: label
  !! label of the checks

  TYPE(ElemShapeData_) :: cell, facet
  INTEGER(I4B) :: nsd

  nsd = SIZE(xcell, 1)

  ! linear shape functions of the line at the end point
  CALL Initiate(obj=cell, nsd=nsd, xidim=1, nns=2, nips=1)
  cell%N = 0.0_DFP
  cell%N(node, 1) = 1.0_DFP
  cell%dNdXi(:, 1, 1) = [-0.5_DFP, 0.5_DFP]

  CALL Initiate(obj=facet, nsd=nsd, xidim=0, nns=1, nips=1)
  facet%N = 1.0_DFP
  facet%ws = 1.0_DFP
  facet%js = 5.0_DFP

  CALL Set(facetobj=facet, cellobj=cell, cellval=xcell, &
           facetval=xcell(:, node:node), cellN=cell%N, facetN=facet%N, &
           celldNdXi=cell%dNdXi, facetdNdXi=facet%dNdXi)

  CALL OK(ABS(facet%js(1) - 1.0_DFP) .LT. tol, label//": facet js = 1")
  CALL OK(ABS(cell%js(1) - 1.0_DFP) .LT. tol, label//": cell js = 1")
  CALL OK(ALL(ABS(facet%normal(:, 1) - normal) .LT. tol), &
          label//": facet normal")
  CALL OK(ALL(ABS(cell%normal(1:nsd, 1) - normal(1:nsd)) .LT. tol), &
          label//": cell normal")
END SUBROUTINE Check

END PROGRAM main
