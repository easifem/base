!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: GetSym builds a symmetric matrix from one triangle
!
! Description:
!   From "U" the result holds S(i,j) = S(j,i) = a(min(i,j), max(i,j)),
!   the upper triangle mirrored. From "L" the result holds
!   S(i,j) = S(j,i) = a(max(i,j), min(i,j)), the lower triangle
!   mirrored. GetSym1 writes the result into a new matrix; GetSym2
!   overwrites the input matrix.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: ASSIGNMENT(=)
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: GetSym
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

! Test 1: from the upper triangle into a new matrix (GetSym1)
BLOCK
  TYPE(CSRMatrix_) :: symMat
  REAL(DFP), ALLOCATABLE :: Bd(:, :)

  CALL GetSym(obj=mat, symObj=symMat, from="U")
  Bd = symMat
  CALL OK(MAXVAL(ABS(Bd - SymOf(Ad, "U"))) .LT. tol, "GetSym1 U: values")
  CALL OK(symMat%csr%nnz .EQ. 10, "GetSym1 U: nnz")
  CALL OK(symMat%csr%IA(n + 1) - 1 .EQ. 10, "GetSym1 U: IA(n+1)")
  CALL OK(TRIM(symMat%matrixProp) .EQ. "SYM", "GetSym1 U: matrixProp")
  CALL DEALLOCATE(symMat)
END BLOCK

! Test 2: from the lower triangle into a new matrix (GetSym1)
BLOCK
  TYPE(CSRMatrix_) :: symMat
  REAL(DFP), ALLOCATABLE :: Bd(:, :)

  CALL GetSym(obj=mat, symObj=symMat, from="L")
  Bd = symMat
  CALL OK(MAXVAL(ABS(Bd - SymOf(Ad, "L"))) .LT. tol, "GetSym1 L: values")
  CALL OK(symMat%csr%nnz .EQ. 10, "GetSym1 L: nnz")
  CALL OK(symMat%csr%IA(n + 1) - 1 .EQ. 10, "GetSym1 L: IA(n+1)")
  CALL DEALLOCATE(symMat)
END BLOCK

! Test 3: from the upper triangle, in place (GetSym2)
BLOCK
  TYPE(CSRMatrix_) :: mat2
  REAL(DFP), ALLOCATABLE :: Bd(:, :)

  CALL InitiateCSR(mat2, Ad)
  CALL GetSym(obj=mat2, from="u")
  Bd = mat2
  CALL OK(MAXVAL(ABS(Bd - SymOf(Ad, "U"))) .LT. tol, "GetSym2 U: values")
  CALL OK(mat2%csr%IA(n + 1) - 1 .EQ. 10, "GetSym2 U: IA(n+1)")
  CALL DEALLOCATE(mat2)
END BLOCK

! Test 4: from the lower triangle, in place (GetSym2)
BLOCK
  TYPE(CSRMatrix_) :: mat2
  REAL(DFP), ALLOCATABLE :: Bd(:, :)

  CALL InitiateCSR(mat2, Ad)
  CALL GetSym(obj=mat2, from="l")
  Bd = mat2
  CALL OK(MAXVAL(ABS(Bd - SymOf(Ad, "L"))) .LT. tol, "GetSym2 L: values")
  CALL OK(mat2%csr%IA(n + 1) - 1 .EQ. 10, "GetSym2 L: IA(n+1)")
  CALL DEALLOCATE(mat2)
END BLOCK

CALL DEALLOCATE(mat)

CONTAINS

! Dense symmetric matrix from the upper ("U") or lower ("L") triangle
FUNCTION SymOf(dense, from) RESULT(ans)
  REAL(DFP), INTENT(IN) :: dense(:, :)
  CHARACTER(1), INTENT(IN) :: from
  REAL(DFP) :: ans(SIZE(dense, 1), SIZE(dense, 2))

  INTEGER(I4B) :: ii, jj

  DO jj = 1, SIZE(dense, 2)
    DO ii = 1, SIZE(dense, 1)
      IF (from .EQ. "U") THEN
        ans(ii, jj) = dense(MIN(ii, jj), MAX(ii, jj))
      ELSE
        ans(ii, jj) = dense(MAX(ii, jj), MIN(ii, jj))
      END IF
    END DO
  END DO
END FUNCTION SymOf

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
