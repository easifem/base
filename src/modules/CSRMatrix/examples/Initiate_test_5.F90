!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: Initiate a CSR matrix as a submatrix (Initiate5)
!
! Description:
!   From the matrix
!     | 1 0 2 |
!     | 0 3 0 |
!     | 4 0 5 |
!   the submatrix of rows i1:i2 and columns j1:j2 is taken. Column
!   indices of the submatrix start at 1. A square block and a 1 x 3
!   row block are checked.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: GetNNZ
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: Shape
USE DOF_Method, ONLY: OPERATOR(.tNodes.)
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(CSRMatrix_) :: obj2

CALL Initiate(obj=obj2, A=[1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, &
                           5.0_DFP], IA=[1, 3, 4, 6], JA=[1, 3, 2, 1, 3])

! Test 1: rows 2:3, columns 1:2, the block | 0 3 |
!                                          | 4 0 |
BLOCK
  TYPE(CSRMatrix_) :: obj

  CALL Initiate(obj=obj, obj2=obj2, i1=2, i2=3, j1=1, j2=2)

  CALL OK(ALL(Shape(obj) .EQ. [2, 2]), "Initiate5: shape 2 x 2")
  CALL OK(GetNNZ(obj) .EQ. 2, "Initiate5: nnz 2 x 2")
  CALL OK(ALL(obj%csr%IA .EQ. [1, 2, 3]), "Initiate5: IA 2 x 2")
  CALL OK(ALL(obj%csr%JA .EQ. [2, 1]), "Initiate5: JA 2 x 2")
  CALL OK(MAXVAL(ABS(obj%A - [3.0_DFP, 4.0_DFP])) .LT. tol, &
          "Initiate5: A 2 x 2")

  CALL DEALLOCATE(obj)
END BLOCK

! Test 2: row 1, columns 1:3, the block | 1 0 2 |
BLOCK
  TYPE(CSRMatrix_) :: obj

  CALL Initiate(obj=obj, obj2=obj2, i1=1, i2=1, j1=1, j2=3)

  CALL OK(ALL(Shape(obj) .EQ. [1, 3]), "Initiate5: shape 1 x 3")
  CALL OK(GetNNZ(obj) .EQ. 2, "Initiate5: nnz 1 x 3")
  CALL OK(ALL(obj%csr%JA .EQ. [1, 3]), "Initiate5: JA 1 x 3")
  CALL OK(MAXVAL(ABS(obj%A - [1.0_DFP, 2.0_DFP])) .LT. tol, &
          "Initiate5: A 1 x 3")
  CALL OK((.tNodes.obj%csr%jdof) .EQ. 3, &
          "Initiate5: jdof has ncol nodes")

  CALL DEALLOCATE(obj)
END BLOCK

CALL DEALLOCATE(obj2)
END PROGRAM main
