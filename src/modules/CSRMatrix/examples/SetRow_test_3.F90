!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: SetRow with node, space component and time component
!
! Description:
!   The rows of the matrix are numbered by the row DOF object
!   (obj%csr%idof). It has one physical variable U on 3 nodes, with
!   2 space components and 2 time components, stored in NODES_FMT.
!   So each node has 4 degrees of freedom, and the matrix has 12 rows:
!
!   row = (nodenum - 1) * 4 + spacecompo + (timecompo - 1) * 2
!
!   The procedures tested are csrMat_setRow7 (scalar) and
!   csrMat_setRow8 (row vector).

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

INTEGER(I4B), PARAMETER :: n = 12
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: Ad(n, n), v(n)
INTEGER(I4B) :: iv
TYPE(DOF_) :: dof

! one physical variable, 2 space and 2 time components
CALL Initiate(obj=dof, tNodes=[3], names=["U"], spacecompo=[2], &
              timecompo=[2], storageFMT=NODES_FMT)
Ad = Tridiagonal(n)
v = [(REAL(-iv, DFP), iv=1, n)]

! Test 1: one space and one time component, scalar (csrMat_setRow7)
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: expected(n, n)

  CALL InitiateCSR(mat, Ad, dof)
  ! node 2, space component 2, time component 1 is row 6
  CALL SetRow(obj=mat, nodenum=2, ivar=1, spacecompo=2, timecompo=1, &
              VALUE=1.5_DFP)

  expected = Ad
  expected(6, :) = OnPattern(Ad(6, :), [(1.5_DFP, iv=1, n)])
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "SetRow(nodenum, ivar, spacecompo, timecompo, value): row 6")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 2: one space and one time component, row vector (csrMat_setRow8)
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: expected(n, n)

  CALL InitiateCSR(mat, Ad, dof)
  ! node 3, space component 1, time component 2 is row 11
  CALL SetRow(obj=mat, nodenum=3, ivar=1, spacecompo=1, timecompo=2, &
              VALUE=v)

  expected = Ad
  expected(11, :) = OnPattern(Ad(11, :), v)
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "SetRow(nodenum, ivar, spacecompo, timecompo, value(:)): row 11")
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
