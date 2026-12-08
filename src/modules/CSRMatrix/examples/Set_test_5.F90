!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Set(obj, VALUE=csr) rejects a matrix with other entries
!
! Description:
!   Set(obj, VALUE, scale) (obj_Set15) copies the stored values of the
!   matrix VALUE into obj. Both matrices must have the same number of
!   stored entries. Matrix a has 3 entries and matrix b has 1 entry.
!   In debug mode, Set(obj=b, VALUE=a) prints an error and leaves b
!   unchanged. A copy between matrices of the same size still works.
!
!   This test needs a Debug build, because the check runs only in
!   debug mode. The error message on stderr is expected.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: Set
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(CSRMatrix_) :: a, b, c

CALL Initiate(obj=a, A=[1.0_DFP, 2.0_DFP, 3.0_DFP], IA=[1, 3, 4], &
              JA=[1, 2, 2])
CALL Initiate(obj=b, A=[0.0_DFP], IA=[1, 2, 2], JA=[1])
CALL Initiate(obj=c, A=[0.0_DFP, 0.0_DFP, 0.0_DFP], IA=[1, 3, 4], &
              JA=[1, 2, 2])

! Test 1: different number of entries, b is not changed
BLOCK
  CALL Set(obj=b, VALUE=a)
  CALL OK(SIZE(b%A) .EQ. 1, "obj_Set15: size of b%A is unchanged")
  CALL OK(ABS(b%A(1)) .LT. tol, "obj_Set15: b%A is unchanged")
END BLOCK

! Test 2: same number of entries, the values are copied and scaled
BLOCK
  CALL Set(obj=c, VALUE=a, scale=2.0_DFP)
  CALL OK(MAXVAL(ABS(c%A - [2.0_DFP, 4.0_DFP, 6.0_DFP])) .LT. tol, &
          "obj_Set15: c = 2 * a")
END BLOCK

CALL DEALLOCATE(a)
CALL DEALLOCATE(b)
CALL DEALLOCATE(c)

END PROGRAM main
