!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Clean with isValues = .FALSE. leaves no stale values
!
! Description:
!   A 3 by 3 matrix stores (1,1) and (3,3) twice. Clean with
!   isValues = .FALSE. removes the duplicates from the pattern, and all
!   values become 0. The old code kept the first 4 old values, which
!   no longer matched the pattern.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: Clean
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(CSRMatrix_) :: mat

CALL Initiate(obj=mat, &
              A=[1.0_DFP, 2.0_DFP, 4.0_DFP, 5.0_DFP, 6.0_DFP, 1.0_DFP], &
              IA=[1, 3, 4, 7], &
              JA=[1, 1, 2, 1, 3, 3])
CALL Clean(mat, isValues=.FALSE._LGT)

! Test 1: pattern without duplicates
BLOCK
  CALL OK(ALL(mat%csr%IA .EQ. [1, 2, 3, 5]), "Clean: IA")
  CALL OK(ALL(mat%csr%JA .EQ. [1, 2, 1, 3]), "Clean: JA")
END BLOCK

! Test 2: values are 0
BLOCK
  CALL OK(SIZE(mat%A) .EQ. 4, "Clean: SIZE(A)")
  CALL OK(ALL(mat%A .EQ. 0.0_DFP), "Clean: values are 0")
END BLOCK

CALL DEALLOCATE(mat)

END PROGRAM main
