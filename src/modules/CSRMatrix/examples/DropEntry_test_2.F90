!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: DropEntry of matrices that are not square
!
! Description:
!   The result must have the same number of rows and columns as the
!   input. Before the fix, it had as many columns as rows.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: ASSIGNMENT(=)
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: DropEntry
USE CSRMatrix_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: more columns than rows
!   | 1 0 2 |
!   | 5 3 4 |
BLOCK
  TYPE(CSRMatrix_) :: mat, ans
  REAL(DFP), ALLOCATABLE :: dense(:, :)
  REAL(DFP), PARAMETER :: expected(2, 3) = RESHAPE([ &
                          0.0_DFP, 0.0_DFP, 0.0_DFP, &
                          5.0_DFP, 3.0_DFP, 4.0_DFP], &
                          [2, 3], ORDER=[2, 1])

  CALL Initiate(obj=mat, &
                A=[1.0_DFP, 2.0_DFP, 5.0_DFP, 3.0_DFP, 4.0_DFP], &
                IA=[1, 3, 6], JA=[1, 3, 1, 2, 3], ncol=3)
  CALL DropEntry(objIn=mat, objOut=ans, droptol=2.5_DFP)
  CALL OK(ans%csr%nrow .EQ. 2 .AND. ans%csr%ncol .EQ. 3, &
          "wide matrix: nrow, ncol")
  CALL OK(ans%csr%nnz .EQ. 3, "wide matrix: nnz")
  dense = ans
  CALL OK(ALL(SHAPE(dense) .EQ. [2, 3]), "wide matrix: shape")
  CALL OK(MAXVAL(ABS(dense - expected)) .LT. tol, "wide matrix: values")
  CALL DEALLOCATE (mat)
  CALL DEALLOCATE (ans)
END BLOCK

! Test 2: more rows than columns
!   | 1 2 |
!   | 0 3 |
!   | 4 5 |
BLOCK
  TYPE(CSRMatrix_) :: mat, ans
  REAL(DFP), ALLOCATABLE :: dense(:, :)
  REAL(DFP), PARAMETER :: expected(3, 2) = RESHAPE([ &
                          0.0_DFP, 0.0_DFP, &
                          0.0_DFP, 3.0_DFP, &
                          4.0_DFP, 5.0_DFP], &
                          [3, 2], ORDER=[2, 1])

  CALL Initiate(obj=mat, &
                A=[1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP], &
                IA=[1, 3, 4, 6], JA=[1, 2, 2, 1, 2], ncol=2)
  CALL DropEntry(objIn=mat, objOut=ans, droptol=2.5_DFP)
  CALL OK(ans%csr%nrow .EQ. 3 .AND. ans%csr%ncol .EQ. 2, &
          "tall matrix: nrow, ncol")
  CALL OK(ans%csr%nnz .EQ. 3, "tall matrix: nnz")
  dense = ans
  CALL OK(ALL(SHAPE(dense) .EQ. [3, 2]), "tall matrix: shape")
  CALL OK(MAXVAL(ABS(dense - expected)) .LT. tol, "tall matrix: values")
  CALL DEALLOCATE (mat)
  CALL DEALLOCATE (ans)
END BLOCK

END PROGRAM main
