!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: SetRow with several nodes, space or time components
!
! Description:
!   The rows of the matrix are numbered by the row DOF object
!   (obj%csr%idof). It has one physical variable U on 3 nodes, with
!   2 space components and 2 time components, stored in NODES_FMT.
!   So each node has 4 degrees of freedom, and the matrix has 12 rows:
!
!   row = (nodenum - 1) * 4 + spacecompo + (timecompo - 1) * 2
!
!   When nodenum, spacecompo or timecompo is a vector, SetRow sets
!   every row that these numbers select. A row vector value(:) of
!   size ncol is used for each of these rows. The procedures tested
!   are csrMat_setRow9 to csrMat_setRow16.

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
REAL(DFP) :: Ad(n, n), v(n), c(n)
INTEGER(I4B) :: iv
TYPE(DOF_) :: dof

! one physical variable, 2 space and 2 time components
CALL Initiate(obj=dof, tNodes=[3], names=["U"], spacecompo=[2], &
              timecompo=[2], storageFMT=NODES_FMT)
Ad = Tridiagonal(n)
v = [(REAL(-iv, DFP), iv=1, n)]
c = 2.5_DFP
!! c is the scalar value as a row vector, used for the expected rows

! Test 1: several time components, scalar (csrMat_setRow9)
BLOCK
  TYPE(CSRMatrix_) :: mat

  CALL InitiateCSR(mat, Ad, dof)
  ! node 1, space component 1, time components 1 and 2: rows 1 and 3
  CALL SetRow(obj=mat, nodenum=1, ivar=1, spacecompo=1, &
              timecompo=[1, 2], VALUE=2.5_DFP)
  CALL OK(MAXVAL(ABS(ToDense(mat) - Expected([1, 3], c))) .LT. tol, &
          "SetRow9: timecompo(:), scalar: rows 1, 3")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 2: several time components, row vector (csrMat_setRow10)
BLOCK
  TYPE(CSRMatrix_) :: mat

  CALL InitiateCSR(mat, Ad, dof)
  ! node 2, space component 2, time components 1 and 2: rows 6 and 8
  CALL SetRow(obj=mat, nodenum=2, ivar=1, spacecompo=2, &
              timecompo=[1, 2], VALUE=v)
  CALL OK(MAXVAL(ABS(ToDense(mat) - Expected([6, 8], v))) .LT. tol, &
          "SetRow10: timecompo(:), value(:): rows 6, 8")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 3: several space components, scalar (csrMat_setRow11)
BLOCK
  TYPE(CSRMatrix_) :: mat

  CALL InitiateCSR(mat, Ad, dof)
  ! node 3, space components 1 and 2, time component 1: rows 9 and 10
  CALL SetRow(obj=mat, nodenum=3, ivar=1, spacecompo=[1, 2], &
              timecompo=1, VALUE=2.5_DFP)
  CALL OK(MAXVAL(ABS(ToDense(mat) - Expected([9, 10], c))) .LT. tol, &
          "SetRow11: spacecompo(:), scalar: rows 9, 10")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 4: several space components, row vector (csrMat_setRow12)
BLOCK
  TYPE(CSRMatrix_) :: mat

  CALL InitiateCSR(mat, Ad, dof)
  ! node 1, space components 1 and 2, time component 2: rows 3 and 4
  CALL SetRow(obj=mat, nodenum=1, ivar=1, spacecompo=[1, 2], &
              timecompo=2, VALUE=v)
  CALL OK(MAXVAL(ABS(ToDense(mat) - Expected([3, 4], v))) .LT. tol, &
          "SetRow12: spacecompo(:), value(:): rows 3, 4")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 5: several nodes and time components, scalar (csrMat_setRow13)
BLOCK
  TYPE(CSRMatrix_) :: mat

  CALL InitiateCSR(mat, Ad, dof)
  ! nodes 1 and 3, space component 1, time components 1 and 2:
  ! rows 1, 3, 9 and 11
  CALL SetRow(obj=mat, nodenum=[1, 3], ivar=1, spacecompo=1, &
              timecompo=[1, 2], VALUE=2.5_DFP)
  CALL OK(MAXVAL(ABS(ToDense(mat) - Expected([1, 3, 9, 11], c))) &
          .LT. tol, "SetRow13: nodenum(:), timecompo(:), scalar")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 6: several nodes and time components, row vector
! (csrMat_setRow14)
BLOCK
  TYPE(CSRMatrix_) :: mat

  CALL InitiateCSR(mat, Ad, dof)
  ! nodes 2 and 3, space component 2, time components 1 and 2:
  ! rows 6, 8, 10 and 12
  CALL SetRow(obj=mat, nodenum=[2, 3], ivar=1, spacecompo=2, &
              timecompo=[1, 2], VALUE=v)
  CALL OK(MAXVAL(ABS(ToDense(mat) - Expected([6, 8, 10, 12], v))) &
          .LT. tol, "SetRow14: nodenum(:), timecompo(:), value(:)")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 7: several nodes and space components, scalar (csrMat_setRow15)
BLOCK
  TYPE(CSRMatrix_) :: mat

  CALL InitiateCSR(mat, Ad, dof)
  ! nodes 1 and 2, space components 1 and 2, time component 1:
  ! rows 1, 2, 5 and 6
  CALL SetRow(obj=mat, nodenum=[1, 2], ivar=1, spacecompo=[1, 2], &
              timecompo=1, VALUE=2.5_DFP)
  CALL OK(MAXVAL(ABS(ToDense(mat) - Expected([1, 2, 5, 6], c))) &
          .LT. tol, "SetRow15: nodenum(:), spacecompo(:), scalar")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 8: several nodes and space components, row vector
! (csrMat_setRow16)
BLOCK
  TYPE(CSRMatrix_) :: mat

  CALL InitiateCSR(mat, Ad, dof)
  ! nodes 2 and 3, space components 1 and 2, time component 2:
  ! rows 7, 8, 11 and 12
  CALL SetRow(obj=mat, nodenum=[2, 3], ivar=1, spacecompo=[1, 2], &
              timecompo=2, VALUE=v)
  CALL OK(MAXVAL(ABS(ToDense(mat) - Expected([7, 8, 11, 12], v))) &
          .LT. tol, "SetRow16: nodenum(:), spacecompo(:), value(:)")
  CALL DEALLOCATE(mat)
END BLOCK

CALL DEALLOCATE(dof)

CONTAINS

! Ad with the given rows set to val at their stored columns
FUNCTION Expected(rows, val) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: rows(:)
  REAL(DFP), INTENT(IN) :: val(:)
  REAL(DFP) :: ans(n, n)

  INTEGER(I4B) :: ii

  ans = Ad
  DO ii = 1, SIZE(rows)
    ans(rows(ii), :) = MERGE(val, 0.0_DFP, Ad(rows(ii), :) .NE. 0.0_DFP)
  END DO
END FUNCTION Expected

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
