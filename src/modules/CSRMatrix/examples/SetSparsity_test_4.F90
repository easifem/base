!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: SetSparsity(obj) sorts each row and keeps values with columns
!
! Description:
!   Test 1: a 3 x 3 matrix is made from A, IA and JA. The column
!   indices and values of row 2 are then put in reverse order by hand.
!   SetSparsity(obj) on the locked pattern sorts the row again and
!   moves each value together with its column index.
!   Test 2: the matrix is initiated with room for 10 entries (nnz = 10)
!   but the pattern has 3; SetSparsity(obj) resizes A to 3 entries.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: SetSparsity
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP

! Test 1: locked pattern, row 2 in reverse order
BLOCK
  TYPE(CSRMatrix_) :: mat
  ! row 1: (1,1)=4, (1,3)=1; row 2: (2,1)=2, (2,2)=5, (2,3)=3;
  ! row 3: (3,3)=6
  REAL(DFP), PARAMETER :: A0(6) = [4.0_DFP, 1.0_DFP, 2.0_DFP, &
                                   5.0_DFP, 3.0_DFP, 6.0_DFP]
  INTEGER(I4B), PARAMETER :: IA0(4) = [1, 3, 6, 7]
  INTEGER(I4B), PARAMETER :: JA0(6) = [1, 3, 1, 2, 3, 3]

  CALL Initiate(obj=mat, A=A0, IA=IA0, JA=JA0)
  CALL OK(mat%csr%isSparsityLock, "locked: pattern is locked")

  ! row 2 holds entries 3 to 5; reverse their order
  mat%csr%JA(3:5) = [3, 2, 1]
  mat%A(3:5) = [3.0_DFP, 5.0_DFP, 2.0_DFP]
  mat%csr%isSorted = .FALSE.

  CALL SetSparsity(mat)
  CALL OK(mat%csr%nnz .EQ. 6_I4B, "locked: nnz")
  CALL OK(ALL(mat%csr%IA .EQ. IA0), "locked: IA")
  CALL OK(ALL(mat%csr%JA .EQ. JA0), "locked: JA sorted")
  CALL OK(SIZE(mat%A) .EQ. 6_I4B, "locked: size of A")
  CALL OK(MAXVAL(ABS(mat%A - A0)) .LT. tol, &
          "locked: values follow their columns")
  CALL OK(mat%csr%isSorted, "locked: pattern is sorted")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 2: A is resized to the number of stored entries
BLOCK
  TYPE(CSRMatrix_) :: mat
  CALL Initiate(obj=mat, ncol=3_I4B, nrow=3_I4B, nnz=10_I4B)
  CALL OK(SIZE(mat%A) .EQ. 10_I4B, "resize: size of A before")
  CALL SetSparsity(obj=mat, row=1_I4B, col=[1_I4B])
  CALL SetSparsity(obj=mat, row=3_I4B, col=[3_I4B, 2_I4B])
  CALL SetSparsity(mat)
  CALL OK(mat%csr%nnz .EQ. 3_I4B, "resize: nnz")
  CALL OK(ALL(mat%csr%IA .EQ. [1, 2, 2, 4]), "resize: IA")
  CALL OK(ALL(mat%csr%JA .EQ. [1, 2, 3]), "resize: JA")
  CALL OK(SIZE(mat%A) .EQ. 3_I4B, "resize: size of A after")
  CALL OK(ALL(mat%A .EQ. 0.0_DFP), "resize: A is zero")
  CALL DEALLOCATE(mat)
END BLOCK

END PROGRAM main
