!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: Initiate7 sorts and locks the pattern of the sum
!
! Description:
!   Regression test of issue 1019. Initiate(obj, obj1, obj2, scale)
!   makes obj = obj1 + scale * obj2. Before the fix, the pattern of obj
!   was not locked and not marked as sorted, so other routines treated
!   it as unfinished. Now the pattern is sorted and locked, with and
!   without isSorted. With
!     obj1 = | 1 0 2 |   obj2 = | 0 1 0 |   scale = 2
!            | 0 3 0 |          | 0 2 0 |
!            | 4 0 5 |          | 1 0 0 |
!   the unsorted algorithm puts the new entries at the end of each row.
!   After the fix, JA is in order in each row.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(CSRMatrix_) :: obj1, obj2

CALL Initiate(obj=obj1, A=[1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, &
                           5.0_DFP], IA=[1, 3, 4, 6], JA=[1, 3, 2, 1, 3])
CALL Initiate(obj=obj2, A=[1.0_DFP, 2.0_DFP, 1.0_DFP], &
              IA=[1, 2, 3, 4], JA=[2, 2, 1])

! Test 1: isSorted is absent
BLOCK
  TYPE(CSRMatrix_) :: obj

  CALL Initiate(obj=obj, obj1=obj1, obj2=obj2, scale=2.0_DFP)

  CALL OK(obj%csr%isSparsityLock, "Initiate7 unsorted: pattern is locked")
  CALL OK(obj%csr%isSorted, "Initiate7 unsorted: isSorted")
  CALL OK(ALL(obj%csr%JA .EQ. [1, 2, 3, 2, 1, 3]), &
          "Initiate7 unsorted: JA in order")
  CALL OK(MAXVAL(ABS(obj%A - [1.0_DFP, 2.0_DFP, 2.0_DFP, 7.0_DFP, &
                              6.0_DFP, 5.0_DFP])) .LT. tol, &
          "Initiate7 unsorted: values follow JA")

  CALL DEALLOCATE(obj)
END BLOCK

! Test 2: isSorted = .TRUE.
BLOCK
  TYPE(CSRMatrix_) :: obj

  CALL Initiate(obj=obj, obj1=obj1, obj2=obj2, scale=2.0_DFP, &
                isSorted=.TRUE._LGT)

  CALL OK(obj%csr%isSparsityLock, "Initiate7 sorted: pattern is locked")
  CALL OK(obj%csr%isSorted, "Initiate7 sorted: isSorted")

  CALL DEALLOCATE(obj)
END BLOCK

CALL DEALLOCATE(obj1)
CALL DEALLOCATE(obj2)

END PROGRAM main
