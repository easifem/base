!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: GetUpperTriangle returns the upper triangle of a CSRMatrix
!
! Description:
!   The upper triangle (diagonal included) of a 4 by 4 matrix is
!   copied into a new CSRMatrix U. The dense copy of U must hold
!   a(i,j) for j >= i and zero elsewhere.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: ASSIGNMENT(=)
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: GetUpperTriangle
USE CSRMatrix_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 4
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: Ad(n, n) = RESHAPE([ &
                        1.0_DFP, 2.0_DFP, 0.0_DFP, 0.0_DFP, &
                        3.0_DFP, 4.0_DFP, 5.0_DFP, 0.0_DFP, &
                        0.0_DFP, 6.0_DFP, 7.0_DFP, 8.0_DFP, &
                        9.0_DFP, 0.0_DFP, 0.0_DFP, 10.0_DFP], &
                        [n, n], ORDER=[2, 1])
!! matrix given row by row
TYPE(CSRMatrix_) :: mat, U

CALL InitiateCSR(mat, Ad)
CALL GetUpperTriangle(obj=mat, U=U)

! Test 1: values of the upper triangle
BLOCK
  REAL(DFP), ALLOCATABLE :: Bd(:, :)
  REAL(DFP) :: expected(n, n)
  INTEGER(I4B) :: ii, jj

  DO jj = 1, n
    DO ii = 1, n
      expected(ii, jj) = MERGE(Ad(ii, jj), 0.0_DFP, jj .GE. ii)
    END DO
  END DO
  Bd = U
  CALL OK(MAXVAL(ABS(Bd - expected)) .LT. tol, "GetUpperTriangle: values")
END BLOCK

! Test 2: size of U
BLOCK
  CALL OK(U%csr%nnz .EQ. 7, "GetUpperTriangle: nnz")
  CALL OK(U%csr%nrow .EQ. n .AND. U%csr%ncol .EQ. n, &
          "GetUpperTriangle: nrow, ncol")
END BLOCK

CALL DEALLOCATE(mat)
CALL DEALLOCATE(U)

CONTAINS

! CSR matrix with the nonzero entries of a dense matrix
SUBROUTINE InitiateCSR(obj, dense)
  TYPE(CSRMatrix_), INTENT(INOUT) :: obj
  REAL(DFP), INTENT(IN) :: dense(:, :)

  REAL(DFP) :: A(SIZE(dense))
  INTEGER(I4B) :: IA(SIZE(dense, 1) + 1), JA(SIZE(dense)), ii, jj, nnz

  nnz = 0
  IA(1) = 1
  DO ii = 1, SIZE(dense, 1)
    DO jj = 1, SIZE(dense, 2)
      IF (dense(ii, jj) .NE. 0.0_DFP) THEN
        nnz = nnz + 1
        A(nnz) = dense(ii, jj)
        JA(nnz) = jj
      END IF
    END DO
    IA(ii + 1) = nnz + 1
  END DO
  CALL Initiate(obj=obj, A=A(1:nnz), IA=IA, JA=JA(1:nnz))
END SUBROUTINE InitiateCSR

END PROGRAM main
