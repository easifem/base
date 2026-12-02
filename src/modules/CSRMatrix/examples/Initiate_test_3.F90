!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: Initiate a CSR matrix from IA, JA and A (Initiate3)
!
! Description:
!   The matrix
!     | 1 0 2 |
!     | 0 3 0 |
!     | 4 0 5 |
!   is given in CSR format. In row 1 the columns are not in order
!   (3 before 1). Initiate sorts the columns of each row and moves the
!   values with them. Without ncol the matrix is square. With ncol a
!   rectangular matrix is made.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: GetNNZ
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: Shape
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(CSRMatrix_) :: mat

! Test 1: square matrix, columns of row 1 not in order
BLOCK
  REAL(DFP) :: dense(3, 3), expected(3, 3)

  CALL Initiate(obj=mat, A=[2.0_DFP, 1.0_DFP, 3.0_DFP, 4.0_DFP, &
                            5.0_DFP], IA=[1, 3, 4, 6], &
                JA=[3, 1, 2, 1, 3], matrixProp="UNSYM")

  expected = RESHAPE([1.0_DFP, 0.0_DFP, 4.0_DFP, &
                      0.0_DFP, 3.0_DFP, 0.0_DFP, &
                      2.0_DFP, 0.0_DFP, 5.0_DFP], [3, 3])
  CALL ToDense(obj=mat, dense=dense)

  CALL OK(ALL(Shape(mat) .EQ. [3, 3]), "Initiate3: square shape")
  CALL OK(GetNNZ(mat) .EQ. 5, "Initiate3: nnz")
  CALL OK(ALL(mat%csr%JA(1:2) .EQ. [1, 3]), "Initiate3: row 1 is sorted")
  CALL OK(ABS(mat%A(1) - 1.0_DFP) .LT. tol, "Initiate3: A moved with JA")
  CALL OK(mat%csr%isSorted, "Initiate3: isSorted is true")
  CALL OK(MAXVAL(ABS(dense - expected)) .LT. tol, "Initiate3: values")
  CALL OK(mat%csrOwnership, "Initiate3: csr is owned")
END BLOCK

! Test 2: rectangular matrix with ncol
!   | 1 0 0 2 |
!   | 0 3 0 0 |
!   | 0 0 4 0 |
BLOCK
  CALL Initiate(obj=mat, A=[1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP], &
                IA=[1, 3, 4, 5], JA=[1, 4, 2, 3], ncol=4)

  CALL OK(ALL(Shape(mat) .EQ. [3, 4]), "Initiate3: shape with ncol")
  CALL OK(GetNNZ(mat) .EQ. 4, "Initiate3: nnz with ncol")
END BLOCK

CALL DEALLOCATE(mat)

CONTAINS

! Dense copy of a CSR matrix
SUBROUTINE ToDense(obj, dense)
  TYPE(CSRMatrix_), INTENT(IN) :: obj
  REAL(DFP), INTENT(OUT) :: dense(:, :)

  INTEGER(I4B) :: ii, kk

  dense = 0.0_DFP
  DO ii = 1, SIZE(dense, 1)
    DO kk = obj%csr%IA(ii), obj%csr%IA(ii + 1) - 1
      dense(ii, obj%csr%JA(kk)) = obj%A(kk)
    END DO
  END DO
END SUBROUTINE ToDense

END PROGRAM main
