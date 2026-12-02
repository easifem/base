!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Element names of GlobalData follow the Gmsh numbering

PROGRAM main
USE GlobalData, ONLY: Hexahedron
USE GlobalData, ONLY: Hexahedron125
USE GlobalData, ONLY: Hexahedron20
USE GlobalData, ONLY: Hexahedron27
USE GlobalData, ONLY: Hexahedron64
USE GlobalData, ONLY: Hexahedron8
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Line
USE GlobalData, ONLY: Line10
USE GlobalData, ONLY: Line11
USE GlobalData, ONLY: Line2
USE GlobalData, ONLY: Line3
USE GlobalData, ONLY: Line4
USE GlobalData, ONLY: Line5
USE GlobalData, ONLY: Line6
USE GlobalData, ONLY: Line7
USE GlobalData, ONLY: Line8
USE GlobalData, ONLY: Line9
USE GlobalData, ONLY: Point
USE GlobalData, ONLY: Point1
USE GlobalData, ONLY: Prism
USE GlobalData, ONLY: Prism15
USE GlobalData, ONLY: Prism18
USE GlobalData, ONLY: Prism6
USE GlobalData, ONLY: Pyramid
USE GlobalData, ONLY: Pyramid13
USE GlobalData, ONLY: Pyramid14
USE GlobalData, ONLY: Pyramid5
USE GlobalData, ONLY: Quadrangle
USE GlobalData, ONLY: Quadrangle16
USE GlobalData, ONLY: Quadrangle25
USE GlobalData, ONLY: Quadrangle36
USE GlobalData, ONLY: Quadrangle4
USE GlobalData, ONLY: Quadrangle8
USE GlobalData, ONLY: Quadrangle9
USE GlobalData, ONLY: Tetrahedron
USE GlobalData, ONLY: Tetrahedron10
USE GlobalData, ONLY: Tetrahedron20
USE GlobalData, ONLY: Tetrahedron35
USE GlobalData, ONLY: Tetrahedron4
USE GlobalData, ONLY: Tetrahedron56
USE GlobalData, ONLY: Triangle
USE GlobalData, ONLY: Triangle10
USE GlobalData, ONLY: Triangle15
USE GlobalData, ONLY: Triangle15a
USE GlobalData, ONLY: Triangle15b
USE GlobalData, ONLY: Triangle21
USE GlobalData, ONLY: Triangle3
USE GlobalData, ONLY: Triangle6
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: linear elements have the Gmsh numbers 1 to 7, the point is 15
BLOCK
  INTEGER(I4B) :: names(8)
  names = [Line, Triangle, Quadrangle, Tetrahedron, Hexahedron, Prism, &
           Pyramid, Point]
  CALL OK(ALL(names .EQ. [1, 2, 3, 4, 5, 6, 7, 15]), "linear elements")
END BLOCK

! Test 2: the plain name is the linear element
BLOCK
  INTEGER(I4B) :: a(8), b(8)
  a = [Line, Triangle, Quadrangle, Tetrahedron, Hexahedron, Prism, &
       Pyramid, Point]
  b = [Line2, Triangle3, Quadrangle4, Tetrahedron4, Hexahedron8, Prism6, &
       Pyramid5, Point1]
  CALL OK(ALL(a .EQ. b), "plain names")
END BLOCK

! Test 3: higher order lines
BLOCK
  INTEGER(I4B) :: names(9)
  names = [Line3, Line4, Line5, Line6, Line7, Line8, Line9, Line10, Line11]
  CALL OK(ALL(names .EQ. [8, 26, 27, 28, 62, 63, 64, 65, 66]), "lines")
END BLOCK

! Test 4: higher order triangles
BLOCK
  INTEGER(I4B) :: names(4)
  names = [Triangle6, Triangle10, Triangle15, Triangle21]
  CALL OK(ALL(names .EQ. [9, 21, 23, 25]), "complete triangles")
  CALL OK(Triangle15a .EQ. Triangle15, "Triangle15a is the complete one")
  CALL OK(Triangle15b .EQ. 24, "Triangle15b is the incomplete one")
END BLOCK

! Test 5: higher order quadrangles
BLOCK
  INTEGER(I4B) :: names(5)
  names = [Quadrangle8, Quadrangle9, Quadrangle16, Quadrangle25, &
           Quadrangle36]
  CALL OK(ALL(names .EQ. [16, 10, 36, 37, 38]), "quadrangles")
END BLOCK

! Test 6: higher order solid elements
BLOCK
  INTEGER(I4B) :: names(4)

  names = [Tetrahedron10, Tetrahedron20, Tetrahedron35, Tetrahedron56]
  CALL OK(ALL(names .EQ. [11, 29, 30, 31]), "tetrahedra")

  names = [Hexahedron20, Hexahedron27, Hexahedron64, Hexahedron125]
  CALL OK(ALL(names .EQ. [17, 12, 92, 93]), "hexahedra")

  names = [Prism15, Prism18, Pyramid13, Pyramid14]
  CALL OK(ALL(names .EQ. [18, 13, 19, 14]), "prisms and pyramids")
END BLOCK

END PROGRAM main
