!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: SymMatSquare computes A * A of a symmetric CSR matrix
!
! Description:
!   The symmetric 3 x 3 matrix
!
!     A = | 2 1 0 |
!         | 1 3 1 |
!         | 0 1 4 |
!
!   has 7 stored entries. Its square is
!
!     A * A = | 5  5  1 |
!             | 5 11  7 |
!             | 1  7 17 |
!
!   which has 9 entries; (1, 3) and (3, 1) are new. obj is not
!   initiated before the call. The old code stopped the program.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: Convert
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: GetNNZ
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: SymMatSquare
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(CSRMatrix_) :: A, obj

CALL Initiate(obj=A, &
              A=[2.0_DFP, 1.0_DFP, 1.0_DFP, 3.0_DFP, 1.0_DFP, &
                 1.0_DFP, 4.0_DFP], &
              IA=[1, 3, 6, 8], JA=[1, 2, 1, 2, 3, 2, 3], &
              matrixProp="SYM")

CALL SymMatSquare(obj=obj, A=A)

! Test 1: pattern of A * A
BLOCK
  CALL OK(GetNNZ(obj) .EQ. 9, "nnz of A * A")
END BLOCK

! Test 2: values of A * A
BLOCK
  REAL(DFP), ALLOCATABLE :: dense(:, :)
  REAL(DFP) :: expected(3, 3)
  expected = RESHAPE([5.0_DFP, 5.0_DFP, 1.0_DFP, &
                      5.0_DFP, 11.0_DFP, 7.0_DFP, &
                      1.0_DFP, 7.0_DFP, 17.0_DFP], [3, 3])
  CALL Convert(To=dense, From=obj)
  CALL OK(ALL(SHAPE(dense) .EQ. [3, 3]), "shape of A * A")
  CALL OK(MAXVAL(ABS(dense - expected)) .LT. tol, "values of A * A")
END BLOCK

! Test 3: A is not changed
BLOCK
  CALL OK(GetNNZ(A) .EQ. 7, "nnz of A is not changed")
END BLOCK

CALL DEALLOCATE(obj)
CALL DEALLOCATE(A)

END PROGRAM main
