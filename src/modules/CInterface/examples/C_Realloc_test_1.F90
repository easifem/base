!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: Testing C_Realloc with C_Malloc and C_Free
!
! C_Realloc is public. It grows a block from C_Malloc and keeps the old
! content.

PROGRAM main
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_ASSOCIATED
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_F_POINTER
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_PTR
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_SIZEOF
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_SIZE_T
USE CInterface, ONLY: C_Free
USE CInterface, ONLY: C_Malloc
USE CInterface, ONLY: C_Realloc
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(C_PTR) :: cptr, newptr
REAL(DFP), POINTER :: vec(:)
REAL(DFP) :: aReal

cptr = C_Malloc(2_C_SIZE_T * C_SIZEOF(aReal))
CALL OK(C_ASSOCIATED(cptr), "C_Realloc: first block allocated")
CALL C_F_POINTER(cptr, vec, [2])
vec = [1.0_DFP, 2.0_DFP]

! Test 1: grow the block to 4 values
newptr = C_Realloc(cptr, 4_C_SIZE_T * C_SIZEOF(aReal))
CALL OK(C_ASSOCIATED(newptr), "C_Realloc: new block allocated")

! Test 2: the old content is kept, the new part can be written
CALL C_F_POINTER(newptr, vec, [4])
CALL OK(ALL(vec(1:2) .EQ. [1.0_DFP, 2.0_DFP]), &
        "C_Realloc: old content kept")
vec(3:4) = [3.0_DFP, 4.0_DFP]
CALL OK(ALL(vec .EQ. [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP]), &
        "C_Realloc: write and read")

CALL C_Free(newptr)
END PROGRAM main
