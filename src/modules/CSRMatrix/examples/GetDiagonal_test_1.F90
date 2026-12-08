!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: GetDiagonal returns a diagonal of a CSRMatrix
!
! Description:
!   The main diagonal of a 4 by 4 matrix is read with and without the
!   positions idiag. A(idiag(i)) must equal diag(i). The diagonal
!   above the main one (offset = 1) holds a(i,i+1).

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: GetDiagonal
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
REAL(DFP), PARAMETER :: mainDiag(n) = [1.0_DFP, 4.0_DFP, 7.0_DFP, &
                                       10.0_DFP]
TYPE(CSRMatrix_) :: mat

CALL InitiateCSR(mat, Ad)

! Test 1: main diagonal and its positions (GetDiagonal1)
BLOCK
  REAL(DFP), ALLOCATABLE :: diag(:)
  INTEGER(I4B), ALLOCATABLE :: idiag(:)

  CALL GetDiagonal(obj=mat, diag=diag, idiag=idiag)
  CALL OK(SIZE(diag) .EQ. n, "GetDiagonal1: size")
  CALL OK(MAXVAL(ABS(diag - mainDiag)) .LT. tol, "GetDiagonal1: diag")
  CALL OK(ALL(idiag .GT. 0), "GetDiagonal1: idiag found")
  CALL OK(MAXVAL(ABS(mat%A(idiag) - diag)) .LT. tol, &
          "GetDiagonal1: A(idiag) = diag")
END BLOCK

! Test 2: diagonal with offset = 1 (GetDiagonal1)
BLOCK
  REAL(DFP), ALLOCATABLE :: diag(:)
  INTEGER(I4B), ALLOCATABLE :: idiag(:)

  CALL GetDiagonal(obj=mat, diag=diag, idiag=idiag, offset=1)
  CALL OK(MAXVAL(ABS(diag(1:3) - [2.0_DFP, 5.0_DFP, 8.0_DFP])) &
          .LT. tol, "GetDiagonal1: offset = 1")
END BLOCK

! Test 3: main diagonal without positions (GetDiagonal2)
BLOCK
  REAL(DFP), ALLOCATABLE :: diag(:)

  CALL GetDiagonal(obj=mat, diag=diag)
  CALL OK(SIZE(diag) .EQ. n, "GetDiagonal2: size")
  CALL OK(MAXVAL(ABS(diag - mainDiag)) .LT. tol, "GetDiagonal2: diag")
END BLOCK

! Test 4: diagonal with offset = -1 (GetDiagonal2)
BLOCK
  REAL(DFP), ALLOCATABLE :: diag(:)

  CALL GetDiagonal(obj=mat, diag=diag, offset=-1)
  CALL OK(MAXVAL(ABS(diag(2:4) - [3.0_DFP, 6.0_DFP, 0.0_DFP])) &
          .LT. tol, "GetDiagonal2: offset = -1")
END BLOCK

CALL DEALLOCATE(mat)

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
