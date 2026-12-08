!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: VTK cell type from a topology and an order
!
! Description:
!   GetVTKElementTypeFromTopology_ takes a topology (a member of
!   TypeElemNameOpt) and an order instead of an element type. It
!   returns the VTK cell type, the node order nptrs and its used size
!   tsize. An unsupported topology or order gives vtk_type = -1 and
!   tsize = 0.

PROGRAM main
USE BaseType, ONLY: TypeElemNameOpt
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT8
USE ReferenceElement_Method, ONLY: GetVTKElementTypeFromTopology_
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(INT8) :: vtk_type
INTEGER(I4B) :: nptrs(27), tsize

! Test 1: quadrangle of order 2 is the 9-node quadrangle
CALL GetVTKElementTypeFromTopology_(TypeElemNameOpt%quadrangle, 2_I4B, &
                                    vtk_type, nptrs, tsize)
CALL OK(vtk_type .EQ. 28 .AND. tsize .EQ. 9, &
        "quadrangle, order 2: VTK_BIQUADRATIC_QUAD")

! Test 2: tetrahedron of order 1
CALL GetVTKElementTypeFromTopology_(TypeElemNameOpt%tetrahedron, 1_I4B, &
                                    vtk_type, nptrs, tsize)
CALL OK(vtk_type .EQ. 10 .AND. tsize .EQ. 4, &
        "tetrahedron, order 1: VTK_TETRA")

! Test 3: hexahedron of order 2 is the 27-node hexahedron
CALL GetVTKElementTypeFromTopology_(TypeElemNameOpt%hexahedron, 2_I4B, &
                                    vtk_type, nptrs, tsize)
CALL OK(vtk_type .EQ. 29 .AND. tsize .EQ. 27, &
        "hexahedron, order 2: VTK_TRIQUADRATIC_HEXAHEDRON")

! Test 4: unknown topology
CALL GetVTKElementTypeFromTopology_(-1_I4B, 1_I4B, vtk_type, nptrs, tsize)
CALL OK(vtk_type .EQ. -1 .AND. tsize .EQ. 0, "unknown topology")

! Test 5: unsupported order
CALL GetVTKElementTypeFromTopology_(TypeElemNameOpt%tetrahedron, 3_I4B, &
                                    vtk_type, nptrs, tsize)
CALL OK(vtk_type .EQ. -1 .AND. tsize .EQ. 0, "tetrahedron, order 3")

END PROGRAM main
