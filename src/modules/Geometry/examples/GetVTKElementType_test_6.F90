!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: GetVTKElementType resizes an allocated nptrs
!
! Description:
!   The same nptrs can be used for elements of different size. After
!   each call its size is the number of nodes of the element.

PROGRAM main
USE GlobalData, ONLY: Hexahedron8
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT8
USE GlobalData, ONLY: Triangle3
USE ReferenceElement_Method, ONLY: GetVTKElementType
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(INT8) :: vtk_type
INTEGER(I4B), ALLOCATABLE :: nptrs(:)
LOGICAL :: isok

! Test 1: nptrs is not allocated
CALL GetVTKElementType(Triangle3, vtk_type, nptrs)
CALL OK(SIZE(nptrs) .EQ. 3, "Triangle3: size")

! Test 2: nptrs is too small
CALL GetVTKElementType(Hexahedron8, vtk_type, nptrs)
CALL OK(vtk_type .EQ. 12, "Hexahedron8: vtk_type")
isok = SIZE(nptrs) .EQ. 8
CALL OK(isok, "Hexahedron8: size")
IF (isok) isok = ALL(nptrs .EQ. [1, 2, 3, 4, 5, 6, 7, 8])
CALL OK(isok, "Hexahedron8: node order")

! Test 3: nptrs is too large
CALL GetVTKElementType(Triangle3, vtk_type, nptrs)
isok = SIZE(nptrs) .EQ. 3
CALL OK(isok, "Triangle3 again: size")
IF (isok) isok = ALL(nptrs .EQ. [1, 2, 3])
CALL OK(isok, "Triangle3 again: node order")

END PROGRAM main
