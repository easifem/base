!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: SetRow with node number and degree of freedom
!
! Description:
!   The rows of the matrix are numbered by the row DOF object
!   (obj%csr%idof). It has two physical variables on 3 nodes: U with
!   2 space components and P with 1, stored in NODES_FMT. So each node
!   has 3 degrees of freedom (U1, U2, P), and the matrix has 9 rows:
!
!   row = (nodenum - 1) * 3 + idof
!
!   where idof is the global degree of freedom number (1 to 3). With
!   ivar, idof is the local number inside the physical variable.
!   The procedures tested are csrMat_setRow2, 4, 5 and 6.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE BaseType, ONLY: DOF_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: SetRow
USE DOF_Method, ONLY: DEALLOCATE
USE DOF_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: NODES_FMT
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 9
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: Ad(n, n), v(n)
INTEGER(I4B) :: iv
TYPE(DOF_) :: dof

! two physical variables, U (2 space components) and P (1 component)
CALL Initiate(obj=dof, tNodes=[3, 3], names=["U", "P"], &
              spacecompo=[2, 1], timecompo=[1, 1], storageFMT=NODES_FMT)
Ad = Tridiagonal(n)
v = [(REAL(-iv, DFP), iv=1, n)]

! Test 1: node and global dof, row vector (csrMat_setRow2)
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: expected(n, n)

  CALL InitiateCSR(mat, Ad, dof)
  ! node 2, global dof 1 (U1) is row 4
  CALL SetRow(obj=mat, nodenum=2, idof=1, VALUE=v)

  expected = Ad
  expected(4, :) = OnPattern(Ad(4, :), v)
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "SetRow(nodenum, idof, value(:)): row 4")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 2: node and global dof, scalar (csrMat_setRow4)
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: expected(n, n)

  CALL InitiateCSR(mat, Ad, dof)
  ! node 3, global dof 2 (U2) is row 8
  CALL SetRow(obj=mat, nodenum=3, idof=2, VALUE=0.5_DFP)

  expected = Ad
  expected(8, :) = OnPattern(Ad(8, :), [(0.5_DFP, iv=1, n)])
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "SetRow(nodenum, idof, value): row 8")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 3: node, variable and local dof, scalar (csrMat_setRow5)
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: expected(n, n)

  CALL InitiateCSR(mat, Ad, dof)
  ! node 2, variable P, local dof 1 (global dof 3) is row 6
  CALL SetRow(obj=mat, nodenum=2, ivar=2, idof=1, VALUE=0.0_DFP)

  expected = Ad
  expected(6, :) = 0.0_DFP
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "SetRow(nodenum, ivar, idof, value): row 6")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 4: node, variable and local dof, row vector (csrMat_setRow6)
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: expected(n, n)

  CALL InitiateCSR(mat, Ad, dof)
  ! node 1, variable U, local dof 2 is row 2
  CALL SetRow(obj=mat, nodenum=1, ivar=1, idof=2, VALUE=v)

  expected = Ad
  expected(2, :) = OnPattern(Ad(2, :), v)
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "SetRow(nodenum, ivar, idof, value(:)): row 2")
  CALL DEALLOCATE(mat)
END BLOCK

CALL DEALLOCATE(dof)

CONTAINS

! Tridiagonal matrix with entries 10 * i + j
FUNCTION Tridiagonal(nn) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: nn
  REAL(DFP) :: ans(nn, nn)

  INTEGER(I4B) :: ii, jj

  ans = 0.0_DFP
  DO ii = 1, nn
    DO jj = MAX(1, ii - 1), MIN(nn, ii + 1)
      ans(ii, jj) = REAL(10 * ii + jj, DFP)
    END DO
  END DO
END FUNCTION Tridiagonal

! Entries of a row vector at the stored columns of a row, zero elsewhere
FUNCTION OnPattern(row, val) RESULT(ans)
  REAL(DFP), INTENT(IN) :: row(:)
  REAL(DFP), INTENT(IN) :: val(:)
  REAL(DFP) :: ans(SIZE(row))

  ans = MERGE(val, 0.0_DFP, row .NE. 0.0_DFP)
END FUNCTION OnPattern

! CSR matrix with the nonzero entries of a dense matrix;
! its rows are numbered by the DOF object rowdof
SUBROUTINE InitiateCSR(mat, dense, rowdof)
  TYPE(CSRMatrix_), INTENT(INOUT) :: mat
  REAL(DFP), INTENT(IN) :: dense(:, :)
  TYPE(DOF_), INTENT(IN) :: rowdof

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
  CALL Initiate(obj=mat, A=A(1:nnz), IA=IA, JA=JA(1:nnz))
  ! Initiate with IA and JA makes a DOF with one dof per row;
  ! replace it by rowdof, which has the same number of rows
  mat%csr%idof = rowdof
END SUBROUTINE InitiateCSR

! Dense copy of a CSR matrix, read from IA, JA and A
FUNCTION ToDense(mat) RESULT(ans)
  TYPE(CSRMatrix_), INTENT(IN) :: mat
  REAL(DFP) :: ans(mat%csr%nrow, mat%csr%ncol)

  INTEGER(I4B) :: ii, kk

  ans = 0.0_DFP
  DO ii = 1, mat%csr%nrow
    DO kk = mat%csr%IA(ii), mat%csr%IA(ii + 1) - 1
      ans(ii, mat%csr%JA(kk)) = mat%A(kk)
    END DO
  END DO
END FUNCTION ToDense

END PROGRAM main
