!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: GetNNZ(obj1, obj2, op) returns zero for an unsupported op
!
! Description:
!   Only op "+" and "-" are implemented. Any other op, such as "*" or
!   "/", gives zero.

PROGRAM main
USE BaseType, ONLY: CSRSparsity_
USE CSRSparsity_Method, ONLY: DEALLOCATE
USE CSRSparsity_Method, ONLY: GetNNZ
USE CSRSparsity_Method, ONLY: Initiate
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

LOGICAL(LGT), PARAMETER :: yes = .TRUE.
TYPE(CSRSparsity_) :: a, b

CALL Initiate(obj=a, IA=[1_I4B, 3_I4B, 4_I4B], &
              JA=[1_I4B, 2_I4B, 2_I4B])
CALL Initiate(obj=b, IA=[1_I4B, 2_I4B, 4_I4B], &
              JA=[2_I4B, 1_I4B, 2_I4B])

! Test 1: op "*" is not implemented
BLOCK
  CALL OK(GetNNZ(obj1=a, obj2=b, op="*") .EQ. 0_I4B, "op *")
  CALL OK(GetNNZ(obj1=a, obj2=b, op="*", isSorted=yes) .EQ. 0_I4B, &
          "op * with isSorted")
END BLOCK

! Test 2: any other character
BLOCK
  CALL OK(GetNNZ(obj1=a, obj2=b, op="/") .EQ. 0_I4B, "op /")
END BLOCK

! Test 3: "+" still works
BLOCK
  CALL OK(GetNNZ(obj1=a, obj2=b, op="+") .EQ. 4_I4B, "op +")
END BLOCK

CALL DEALLOCATE (a)
CALL DEALLOCATE (b)

END PROGRAM main
