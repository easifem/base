!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: SetColumn with several node numbers
!
! Description:
!   The columns are found from the column DOF of the matrix
!   (`obj%csr%jdof`) with `GetNodeLoc`. The column DOF has one
!   variable with 2 nodes, 2 space components and 2 time components,
!   so the matrix is 8 by 8 and all entries are stored. The tests cover
!   csrMat_setColumn13 to csrMat_setColumn16. When several columns are
!   set with a vector value, every column gets the same vector.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: SetColumn
USE DOF_Method, ONLY: GetNodeLoc
USE DOF_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: FMT_NODES
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 8
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

TYPE(CSRMatrix_) :: mat
REAL(DFP) :: Ad(n, n), expected(n, n), val(n)
INTEGER(I4B) :: cols(4), ii, jj

DO jj = 1, n
  DO ii = 1, n
    Ad(ii, jj) = REAL(10 * ii + jj, DFP)
  END DO
END DO
DO ii = 1, n
  val(ii) = -REAL(ii, DFP)
END DO

! Test 1: nodes and time components, scalar value (csrMat_setColumn13)
BLOCK
  CALL InitiateMatrix(mat, Ad)
  cols = GetNodeLoc(obj=mat%csr%jdof, nodenum=[1, 2], ivar=1, &
                    spacecompo=1, timecompo=[1, 2])

  CALL SetColumn(obj=mat, nodenum=[1, 2], ivar=1, spacecompo=1, &
                 timecompo=[1, 2], VALUE=4.0_DFP)

  expected = Ad
  expected(:, cols) = 4.0_DFP
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "SetColumn(nodenum(:), ivar, spacecompo, timecompo(:), value)")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 2: nodes and time components, vector value (csrMat_setColumn14)
BLOCK
  CALL InitiateMatrix(mat, Ad)
  cols = GetNodeLoc(obj=mat%csr%jdof, nodenum=[1, 2], ivar=1, &
                    spacecompo=2, timecompo=[1, 2])

  CALL SetColumn(obj=mat, nodenum=[1, 2], ivar=1, spacecompo=2, &
                 timecompo=[1, 2], VALUE=val)

  expected = Ad
  DO jj = 1, SIZE(cols)
    expected(:, cols(jj)) = val
  END DO
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "SetColumn(nodenum(:), ivar, spacecompo, timecompo(:), "// &
          "value(:))")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 3: nodes and space components, scalar value (csrMat_setColumn15)
BLOCK
  CALL InitiateMatrix(mat, Ad)
  cols = GetNodeLoc(obj=mat%csr%jdof, nodenum=[1, 2], ivar=1, &
                    spacecompo=[1, 2], timecompo=2)

  CALL SetColumn(obj=mat, nodenum=[1, 2], ivar=1, spacecompo=[1, 2], &
                 timecompo=2, VALUE=-6.0_DFP)

  expected = Ad
  expected(:, cols) = -6.0_DFP
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "SetColumn(nodenum(:), ivar, spacecompo(:), timecompo, value)")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 4: nodes and space components, vector value (csrMat_setColumn16)
BLOCK
  CALL InitiateMatrix(mat, Ad)
  cols = GetNodeLoc(obj=mat%csr%jdof, nodenum=[1, 2], ivar=1, &
                    spacecompo=[1, 2], timecompo=1)

  CALL SetColumn(obj=mat, nodenum=[1, 2], ivar=1, spacecompo=[1, 2], &
                 timecompo=1, VALUE=val)

  expected = Ad
  DO jj = 1, SIZE(cols)
    expected(:, cols(jj)) = val
  END DO
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "SetColumn(nodenum(:), ivar, spacecompo(:), timecompo, "// &
          "value(:))")
  CALL DEALLOCATE(mat)
END BLOCK

CONTAINS

! CSR matrix with all entries of a dense matrix; the column DOF has
! one variable with 2 nodes, 2 space and 2 time components
SUBROUTINE InitiateMatrix(obj, dense)
  TYPE(CSRMatrix_), INTENT(INOUT) :: obj
  REAL(DFP), INTENT(IN) :: dense(:, :)

  REAL(DFP) :: A(SIZE(dense))
  INTEGER(I4B) :: IA(SIZE(dense, 1) + 1), JA(SIZE(dense)), i, j, nnz

  nnz = 0
  IA(1) = 1
  DO i = 1, SIZE(dense, 1)
    DO j = 1, SIZE(dense, 2)
      nnz = nnz + 1
      A(nnz) = dense(i, j)
      JA(nnz) = j
    END DO
    IA(i + 1) = nnz + 1
  END DO
  CALL Initiate(obj=obj, A=A, IA=IA, JA=JA, ncol=SIZE(dense, 2))
  CALL Initiate(obj=obj%csr%jdof, tNodes=[2], names=["U"], &
                spacecompo=[2], timecompo=[2], storageFMT=FMT_NODES)
END SUBROUTINE InitiateMatrix

! Dense copy of a CSR matrix
FUNCTION ToDense(obj) RESULT(ans)
  TYPE(CSRMatrix_), INTENT(IN) :: obj
  REAL(DFP) :: ans(obj%csr%nrow, obj%csr%ncol)

  INTEGER(I4B) :: i, k

  ans = 0.0_DFP
  DO i = 1, obj%csr%nrow
    DO k = obj%csr%IA(i), obj%csr%IA(i + 1) - 1
      ans(i, obj%csr%JA(k)) = obj%A(k)
    END DO
  END DO
END FUNCTION ToDense

END PROGRAM main
