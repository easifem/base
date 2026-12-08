!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing TotalEntities_Hexahedron for linear and quadratic types

PROGRAM main
USE GlobalData, ONLY: Hexahedron20
USE GlobalData, ONLY: Hexahedron27
USE GlobalData, ONLY: Hexahedron8
USE GlobalData, ONLY: I4B
USE ReferenceHexahedron_Method, ONLY: TotalEntities_Hexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: points, edges, faces and cells of Hexahedron8
BLOCK
  INTEGER(I4B) :: ans(4)

  ans = TotalEntities_Hexahedron(Hexahedron8)
  CALL OK(ALL(ans .EQ. [8, 12, 6, 1]), "Hexahedron8 entities")
END BLOCK

! Test 2: only the point count changes with the order
BLOCK
  INTEGER(I4B) :: ans(4)

  ans = TotalEntities_Hexahedron(Hexahedron20)
  CALL OK(ALL(ans .EQ. [20, 12, 6, 1]), "Hexahedron20 entities")

  ans = TotalEntities_Hexahedron(Hexahedron27)
  CALL OK(ALL(ans .EQ. [27, 12, 6, 1]), "Hexahedron27 entities")
END BLOCK

END PROGRAM main
