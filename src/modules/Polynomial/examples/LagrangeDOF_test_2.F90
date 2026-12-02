!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Total Lagrange DOF of all elements, with order and with p, q, r

PROGRAM main
USE GlobalData, ONLY: Hexahedron
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Line
USE GlobalData, ONLY: Line3
USE GlobalData, ONLY: Point
USE GlobalData, ONLY: Prism
USE GlobalData, ONLY: Pyramid
USE GlobalData, ONLY: Quadrangle
USE GlobalData, ONLY: Tetrahedron
USE GlobalData, ONLY: Triangle
USE LagrangePolynomialUtility, ONLY: LagrangeDOF
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: one order for all directions
BLOCK
  INTEGER(I4B), PARAMETER :: order = 3
  CALL OK(LagrangeDOF(order=order, elemType=Point) .EQ. 1, "Point")
  CALL OK(LagrangeDOF(order=order, elemType=Line) .EQ. 4, "Line")
  CALL OK(LagrangeDOF(order=order, elemType=Triangle) .EQ. 10, "Triangle")
  CALL OK(LagrangeDOF(order=order, elemType=Quadrangle) .EQ. 16, &
          "Quadrangle")
  CALL OK(LagrangeDOF(order=order, elemType=Tetrahedron) .EQ. 20, &
          "Tetrahedron")
  CALL OK(LagrangeDOF(order=order, elemType=Hexahedron) .EQ. 64, &
          "Hexahedron")
  CALL OK(LagrangeDOF(order=order, elemType=Prism) .EQ. 40, "Prism")
  CALL OK(LagrangeDOF(order=order, elemType=Pyramid) .EQ. 30, "Pyramid")
END BLOCK

! Test 2: an element with a high order name uses its topology
BLOCK
  CALL OK(LagrangeDOF(order=4_I4B, elemType=Line3) .EQ. 5, &
          "Line3 counts as a line")
END BLOCK

! Test 3: order 0 gives one function on every element
BLOCK
  INTEGER(I4B) :: elems(7), ii
  elems = [Line, Triangle, Quadrangle, Tetrahedron, Hexahedron, Prism, &
           Pyramid]
  DO ii = 1, SIZE(elems)
    CALL OK(LagrangeDOF(order=0_I4B, elemType=elems(ii)) .EQ. 1, &
            "Order 0 gives one function")
  END DO
END BLOCK

! Test 4: p, q, r overload on tensor product elements
BLOCK
  CALL OK(LagrangeDOF(p=2_I4B, q=3_I4B, r=9_I4B, elemType=Quadrangle) &
          .EQ. 12, "Quadrangle uses p and q")
  CALL OK(LagrangeDOF(p=1_I4B, q=2_I4B, r=3_I4B, elemType=Hexahedron) &
          .EQ. 24, "Hexahedron uses p, q and r")
END BLOCK

! Test 5: p, q, r overload uses only p on the other elements
BLOCK
  INTEGER(I4B), PARAMETER :: p = 2, q = 5, r = 7
  CALL OK(LagrangeDOF(p=p, q=q, r=r, elemType=Point) .EQ. 1, "Point")
  CALL OK(LagrangeDOF(p=p, q=q, r=r, elemType=Line) .EQ. 3, &
          "Line uses p only")
  CALL OK(LagrangeDOF(p=p, q=q, r=r, elemType=Triangle) .EQ. 6, &
          "Triangle uses p only")
  CALL OK(LagrangeDOF(p=p, q=q, r=r, elemType=Tetrahedron) .EQ. 10, &
          "Tetrahedron uses p only")
  CALL OK(LagrangeDOF(p=p, q=q, r=r, elemType=Prism) .EQ. 18, &
          "Prism uses p only")
  CALL OK(LagrangeDOF(p=p, q=q, r=r, elemType=Pyramid) .EQ. 14, &
          "Pyramid uses p only")
END BLOCK
END PROGRAM main
