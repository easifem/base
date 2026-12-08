!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: Convert a CSRMatrix (or raw CSR arrays) to a dense matrix
!
! Description:
!   A 4 by 4 matrix is stored in CSR format and converted back to a
!   dense matrix in four ways: from the raw arrays A, IA, JA; with
!   Convert(To, From); with the assignment `dense = csr`; and to a
!   RealMatrix_ with the assignment `realMat = csr`.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE BaseType, ONLY: RealMatrix_
USE CSRMatrix_Method, ONLY: ASSIGNMENT(=)
USE CSRMatrix_Method, ONLY: Convert
USE CSRMatrix_Method, ONLY: DEALLOCATE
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
TYPE(CSRMatrix_) :: mat

CALL InitiateCSR(mat, Ad)

! Test 1: raw CSR arrays to dense (Convert1)
BLOCK
  REAL(DFP), ALLOCATABLE :: Bd(:, :)
  CALL Convert(A=mat%A, IA=mat%csr%IA, JA=mat%csr%JA, mat=Bd)
  CALL OK(ALL(SHAPE(Bd) .EQ. [n, n]), "Convert1: shape")
  CALL OK(MAXVAL(ABS(Bd - Ad)) .LT. tol, "Convert1: values")
END BLOCK

! Test 2: CSRMatrix_ to dense (Convert2)
BLOCK
  REAL(DFP), ALLOCATABLE :: Bd(:, :)
  CALL Convert(To=Bd, From=mat)
  CALL OK(ALL(SHAPE(Bd) .EQ. [n, n]), "Convert2: shape")
  CALL OK(MAXVAL(ABS(Bd - Ad)) .LT. tol, "Convert2: values")
END BLOCK

! Test 3: assignment dense = csr, old values are overwritten
BLOCK
  REAL(DFP), ALLOCATABLE :: Bd(:, :)
  ALLOCATE (Bd(n, n))
  Bd = -1.0_DFP
  Bd = mat
  CALL OK(MAXVAL(ABS(Bd - Ad)) .LT. tol, "dense = csr")
END BLOCK

! Test 4: assignment RealMatrix_ = csr (Convert3)
BLOCK
  TYPE(RealMatrix_) :: rmat
  rmat = mat
  CALL OK(ALL(SHAPE(rmat%val) .EQ. [n, n]), "Convert3: shape")
  CALL OK(MAXVAL(ABS(rmat%val - Ad)) .LT. tol, "Convert3: values")
  CALL OK(rmat%tDimension .EQ. 2, "Convert3: tDimension")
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
