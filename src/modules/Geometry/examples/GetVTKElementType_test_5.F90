!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: VTK cell type of a pyramid from its topology and order
!
! Description:
!   GetVTKElementTypeFromTopology_ takes the order of the pyramid. Order 1
!   gives VTK_PYRAMID (14). Order 2 gives VTK_QUADRATIC_PYRAMID (27), with
!   the same node order as Pyramid13. Any other order is not supported,
!   also when its value is the element type Pyramid13.

PROGRAM main
USE BaseType, ONLY: TypeElemNameOpt
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT8
USE GlobalData, ONLY: Pyramid13
USE ReferenceElement_Method, ONLY: GetVTKElementType_
USE ReferenceElement_Method, ONLY: GetVTKElementTypeFromTopology_
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: order 1
BLOCK
  INTEGER(INT8) :: vtk_type
  INTEGER(I4B) :: nptrs(14), tsize
  CALL GetVTKElementTypeFromTopology_(TypeElemNameOpt%pyramid, 1_I4B, &
                                      vtk_type, nptrs, tsize)
  CALL OK(vtk_type .EQ. 14 .AND. tsize .EQ. 5, "order 1: VTK_PYRAMID")
END BLOCK

! Test 2: order 2 is the same as Pyramid13
BLOCK
  INTEGER(INT8) :: vtk_type, vtk_type2
  INTEGER(I4B) :: nptrs(14), nptrs2(14), tsize, tsize2
  nptrs = 0
  nptrs2 = 0
  CALL GetVTKElementTypeFromTopology_(TypeElemNameOpt%pyramid, 2_I4B, &
                                      vtk_type, nptrs, tsize)
  CALL OK(vtk_type .EQ. 27, "order 2: VTK_QUADRATIC_PYRAMID")
  CALL OK(tsize .EQ. 13, "order 2: tsize")

  CALL GetVTKElementType_(Pyramid13, vtk_type2, nptrs2, tsize2)
  CALL OK(vtk_type .EQ. vtk_type2 .AND. tsize .EQ. tsize2 .AND. &
          ALL(nptrs .EQ. nptrs2), "order 2: same as Pyramid13")
END BLOCK

! Test 3: unsupported orders
BLOCK
  INTEGER(INT8) :: vtk_type
  INTEGER(I4B) :: nptrs(14), tsize
  CALL GetVTKElementTypeFromTopology_(TypeElemNameOpt%pyramid, 3_I4B, &
                                      vtk_type, nptrs, tsize)
  CALL OK(vtk_type .EQ. -1 .AND. tsize .EQ. 0, "order 3: unsupported")

  CALL GetVTKElementTypeFromTopology_(TypeElemNameOpt%pyramid, Pyramid13, &
                                      vtk_type, nptrs, tsize)
  CALL OK(vtk_type .EQ. -1 .AND. tsize .EQ. 0, "order 19: unsupported")
END BLOCK

END PROGRAM main
