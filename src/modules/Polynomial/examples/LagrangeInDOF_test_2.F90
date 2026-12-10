!> author: Vikas Sharma, Ph.D.
! date: 2026-12-10
! summary: LagrangeInDOF returns 0 for order 0 on every element.

PROGRAM main
USE GlobalData, ONLY: Hexahedron
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Line
USE GlobalData, ONLY: Point
USE GlobalData, ONLY: Prism
USE GlobalData, ONLY: Pyramid
USE GlobalData, ONLY: Quadrangle
USE GlobalData, ONLY: Tetrahedron
USE GlobalData, ONLY: Triangle
USE LagrangePolynomialUtility, ONLY: LagrangeInDOF
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL OK(LagrangeInDOF(order=0_I4B, elemType=Point) == 0, &
        "order 0, Point: 0")
CALL OK(LagrangeInDOF(order=0_I4B, elemType=Line) == 0, &
        "order 0, Line: 0")
CALL OK(LagrangeInDOF(order=0_I4B, elemType=Triangle) == 0, &
        "order 0, Triangle: 0")
CALL OK(LagrangeInDOF(order=0_I4B, elemType=Quadrangle) == 0, &
        "order 0, Quadrangle: 0")
CALL OK(LagrangeInDOF(order=0_I4B, elemType=Tetrahedron) == 0, &
        "order 0, Tetrahedron: 0")
CALL OK(LagrangeInDOF(order=0_I4B, elemType=Hexahedron) == 0, &
        "order 0, Hexahedron: 0")
CALL OK(LagrangeInDOF(order=0_I4B, elemType=Prism) == 0, &
        "order 0, Prism: 0")
CALL OK(LagrangeInDOF(order=0_I4B, elemType=Pyramid) == 0, &
        "order 0, Pyramid: 0")

! positive orders are unchanged
CALL OK(LagrangeInDOF(order=2_I4B, elemType=Line) == 1, &
        "order 2, Line: 1")
CALL OK(LagrangeInDOF(order=3_I4B, elemType=Triangle) == 1, &
        "order 3, Triangle: 1")
END PROGRAM main
