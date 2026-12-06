!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: GetBlockRow selects entries by column number, not by
! storage position
!
! Description:
!   Regression test for issue #686. The 6 x 6 sparse matrix has two
!   entries in each row i: column i and column 7 - i, stored in this
!   order, with A(i, j) = 10 i + j. Rows and columns use the same DOF_
!   object in FMT_DOF: U (scalar, 3 nodes, columns 1 to 3) and P
!   (scalar, 3 nodes, columns 4 to 6). The storage positions of the
!   entries do not match their column numbers.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: GetBlockRow
USE CSRMatrix_Method, ONLY: Initiate
USE DOF_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: FMT_DOF
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 6
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(CSRMatrix_) :: mat
REAL(DFP) :: VALUE(n), expected(n)

CALL InitiateMat(mat)

! Test 1: row 5, block column 1; entry A(5, 2) is at position 10
BLOCK
  VALUE = -1.0_DFP
  CALL GetBlockRow(obj=mat, jvar=1, irow=5, VALUE=VALUE)
  expected = 0.0_DFP
  expected(2) = 52.0_DFP
  CALL OK(ALL(ABS(VALUE - expected) .LT. tol), &
          "GetBlockRow1: row 5, jvar 1")
END BLOCK

! Test 2: row 1, block column 2; entry A(1, 6) is at position 2
BLOCK
  VALUE = -1.0_DFP
  CALL GetBlockRow(obj=mat, jvar=2, irow=1, VALUE=VALUE)
  expected = 0.0_DFP
  expected(6) = 16.0_DFP
  CALL OK(ALL(ABS(VALUE - expected) .LT. tol), &
          "GetBlockRow1: row 1, jvar 2")
END BLOCK

! Test 3: rows [4, 5], block column 2, with addContribution and scale
BLOCK
  VALUE = 1.0_DFP
  CALL GetBlockRow(obj=mat, jvar=2, irow=[4, 5], VALUE=VALUE, &
                   scale=2.0_DFP, addContribution=.TRUE._LGT)
  expected = 1.0_DFP
  expected(4) = 1.0_DFP + 2.0_DFP * 44.0_DFP
  expected(5) = 1.0_DFP + 2.0_DFP * 55.0_DFP
  CALL OK(ALL(ABS(VALUE - expected) .LT. tol), &
          "GetBlockRow1b: rows [4, 5], jvar 2, addContribution")
END BLOCK

CALL DEALLOCATE(mat)

CONTAINS

! Sparse matrix with entries (i, i) and (i, 7 - i), A(i, j) = 10 i + j
SUBROUTINE InitiateMat(obj)
  TYPE(CSRMatrix_), INTENT(INOUT) :: obj

  REAL(DFP) :: A(2 * n)
  INTEGER(I4B) :: IA(n + 1), JA(2 * n), ii

  IA(1) = 1
  DO ii = 1, n
    JA(2 * ii - 1) = ii
    JA(2 * ii) = n + 1 - ii
    A(2 * ii - 1) = REAL(10 * ii + ii, DFP)
    A(2 * ii) = REAL(10 * ii + n + 1 - ii, DFP)
    IA(ii + 1) = 2 * ii + 1
  END DO
  CALL Initiate(obj=obj, A=A, IA=IA, JA=JA, ncol=n)

  CALL Initiate(obj=obj%csr%idof, tNodes=[3, 3], names=["U", "P"], &
                spacecompo=[-1, -1], timecompo=[1, 1], storagefmt=FMT_DOF)
  CALL Initiate(obj=obj%csr%jdof, tNodes=[3, 3], names=["U", "P"], &
                spacecompo=[-1, -1], timecompo=[1, 1], storagefmt=FMT_DOF)
END SUBROUTINE InitiateMat

END PROGRAM main
