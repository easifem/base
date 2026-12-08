!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: VTK cell type and node order of linear and quadratic elements
!
! Description:
!   GetVTKElementType(elemType, vtk_type, nptrs) returns the VTK cell
!   type and allocates nptrs if needed. nptrs(i) is the easifem node at
!   VTK node i. GetVTKElementType_ writes into a caller array and also
!   returns its used size.

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT8
USE GlobalData, ONLY: Hexahedron8
USE GlobalData, ONLY: Line2
USE GlobalData, ONLY: Point1
USE GlobalData, ONLY: Prism6
USE GlobalData, ONLY: Pyramid5
USE GlobalData, ONLY: Quadrangle4
USE GlobalData, ONLY: Tetrahedron10
USE ReferenceElement_Method, ONLY: GetVTKElementType
USE ReferenceElement_Method, ONLY: GetVTKElementType_
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: allocatable form allocates nptrs
BLOCK
  INTEGER(INT8) :: vtk_type
  INTEGER(I4B), ALLOCATABLE :: nptrs(:)
  CALL GetVTKElementType(Quadrangle4, vtk_type, nptrs)
  CALL OK(vtk_type .EQ. 9, "Quadrangle4: VTK_QUAD")
  CALL OK(SIZE(nptrs) .EQ. 4, "Quadrangle4: nptrs allocated")
  CALL OK(ALL(nptrs .EQ. [1, 2, 3, 4]), "Quadrangle4: node order")
END BLOCK

! Test 2: linear elements keep the node order
BLOCK
  INTEGER(INT8) :: vtk_type
  INTEGER(I4B) :: nptrs(10), tsize
  CALL GetVTKElementType_(Point1, vtk_type, nptrs, tsize)
  CALL OK(vtk_type .EQ. 1 .AND. tsize .EQ. 1, "Point1: VTK_VERTEX")
  CALL GetVTKElementType_(Line2, vtk_type, nptrs, tsize)
  CALL OK(vtk_type .EQ. 3 .AND. tsize .EQ. 2, "Line2: VTK_LINE")
  CALL GetVTKElementType_(Hexahedron8, vtk_type, nptrs, tsize)
  CALL OK(vtk_type .EQ. 12 .AND. tsize .EQ. 8, &
          "Hexahedron8: VTK_HEXAHEDRON")
  CALL OK(ALL(nptrs(1:8) .EQ. [1, 2, 3, 4, 5, 6, 7, 8]), &
          "Hexahedron8: node order")
  CALL GetVTKElementType_(Prism6, vtk_type, nptrs, tsize)
  CALL OK(vtk_type .EQ. 13 .AND. tsize .EQ. 6, "Prism6: VTK_WEDGE")
  CALL GetVTKElementType_(Pyramid5, vtk_type, nptrs, tsize)
  CALL OK(vtk_type .EQ. 14 .AND. tsize .EQ. 5, "Pyramid5: VTK_PYRAMID")
END BLOCK

! Test 3: Tetrahedron10 swaps the last two edge nodes
BLOCK
  INTEGER(INT8) :: vtk_type
  INTEGER(I4B) :: nptrs(10), tsize
  CALL GetVTKElementType_(Tetrahedron10, vtk_type, nptrs, tsize)
  CALL OK(vtk_type .EQ. 24 .AND. tsize .EQ. 10, &
          "Tetrahedron10: VTK_QUADRATIC_TETRA")
  CALL OK(ALL(nptrs .EQ. [1, 2, 3, 4, 5, 6, 7, 8, 10, 9]), &
          "Tetrahedron10: node order")
END BLOCK

! Test 4: unknown element type
BLOCK
  INTEGER(INT8) :: vtk_type
  INTEGER(I4B) :: nptrs(10), tsize
  CALL GetVTKElementType_(-1_I4B, vtk_type, nptrs, tsize)
  CALL OK(vtk_type .EQ. -1 .AND. tsize .EQ. 0, "unknown element type")
END BLOCK

END PROGRAM main
