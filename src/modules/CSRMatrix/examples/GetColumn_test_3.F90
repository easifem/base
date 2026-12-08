!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: GetColumn with several components or nodes
!   (csrMat_GetColumn5, 6, 7, 8)
!
! Description:
!   A dense 3 x 8 matrix with entries A(i, j) = 10 i + j is stored as
!   a CSR matrix. The columns are described by a DOF object with one
!   physical variable, 2 nodes, 2 space components and 2 time
!   components, stored node by node (FMT_NODES). So column
!   (nodenum - 1) * 4 + idof holds the degree of freedom idof of node
!   nodenum, where idof = spacecompo + (timecompo - 1) * 2.
!   When an array of nodes or components is given, several columns
!   are selected. With addContribution, their sum times scale is
!   added to VALUE.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: GetColumn
USE CSRMatrix_Method, ONLY: Initiate
USE DOF_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: FMT_NODES
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: nrow = 3, ncol = 8
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(CSRMatrix_) :: mat
REAL(DFP) :: Ad(nrow, ncol)
INTEGER(I4B) :: ii, jj

DO jj = 1, ncol
  DO ii = 1, nrow
    Ad(ii, jj) = REAL(10 * ii + jj, DFP)
  END DO
END DO
CALL InitiateCSR(mat, Ad)

! The columns: 1 variable, 2 nodes, 2 space and 2 time components
CALL Initiate(obj=mat%csr%jdof, tNodes=[2], names=["U"], &
              spacecompo=[2], timecompo=[2], storageFMT=FMT_NODES)

! Test 1: node 2, space 1, time 1 and 2 are columns 5 and 7
! (csrMat_GetColumn5)
BLOCK
  REAL(DFP) :: VALUE(nrow)
  VALUE = 0.0_DFP
  CALL GetColumn(obj=mat, nodenum=2, ivar=1, spacecompo=1, &
                 timecompo=[1, 2], VALUE=VALUE, &
                 addContribution=.TRUE._LGT)
  CALL OK(ALL(ABS(VALUE - (Ad(:, 5) + Ad(:, 7))) .LT. tol), &
          "GetColumn5: column 5 + column 7")
END BLOCK

! Test 2: one time component gives one column (csrMat_GetColumn5)
BLOCK
  REAL(DFP) :: VALUE(nrow)
  VALUE = -1.0_DFP
  CALL GetColumn(obj=mat, nodenum=1, ivar=1, spacecompo=2, &
                 timecompo=[1], VALUE=VALUE)
  CALL OK(ALL(ABS(VALUE - Ad(:, 2)) .LT. tol), "GetColumn5: column 2")
END BLOCK

! Test 3: node 1, space 1 and 2, time 2 are columns 3 and 4
! (csrMat_GetColumn6)
BLOCK
  REAL(DFP) :: VALUE(nrow)
  VALUE = 1.0_DFP
  CALL GetColumn(obj=mat, nodenum=1, ivar=1, spacecompo=[1, 2], &
                 timecompo=2, VALUE=VALUE, scale=2.0_DFP, &
                 addContribution=.TRUE._LGT)
  CALL OK(ALL(ABS(VALUE - (1.0_DFP + 2.0_DFP * (Ad(:, 3) + Ad(:, 4)))) &
              .LT. tol), "GetColumn6: VALUE + 2 * (column 3 + 4)")
END BLOCK

! Test 4: nodes 1 and 2, space 2, time 1 and 2 are columns 2, 4, 6, 8
! (csrMat_GetColumn7)
BLOCK
  REAL(DFP) :: VALUE(nrow)
  VALUE = 0.0_DFP
  CALL GetColumn(obj=mat, nodenum=[1, 2], ivar=1, spacecompo=2, &
                 timecompo=[1, 2], VALUE=VALUE, &
                 addContribution=.TRUE._LGT)
  CALL OK(ALL(ABS(VALUE - (Ad(:, 2) + Ad(:, 4) + Ad(:, 6) + Ad(:, 8))) &
              .LT. tol), "GetColumn7: column 2 + 4 + 6 + 8")
END BLOCK

! Test 5: nodes 1 and 2, space 1 and 2, time 1 are columns 1, 2, 5, 6
! (csrMat_GetColumn8)
BLOCK
  REAL(DFP) :: VALUE(nrow)
  VALUE = 0.0_DFP
  CALL GetColumn(obj=mat, nodenum=[1, 2], ivar=1, spacecompo=[1, 2], &
                 timecompo=1, VALUE=VALUE, &
                 addContribution=.TRUE._LGT)
  CALL OK(ALL(ABS(VALUE - (Ad(:, 1) + Ad(:, 2) + Ad(:, 5) + Ad(:, 6))) &
              .LT. tol), "GetColumn8: column 1 + 2 + 5 + 6")
END BLOCK

CALL DEALLOCATE(mat)

CONTAINS

! CSR matrix with the nonzero entries of a dense matrix
SUBROUTINE InitiateCSR(mat, Ad)
  TYPE(CSRMatrix_), INTENT(INOUT) :: mat
  REAL(DFP), INTENT(IN) :: Ad(:, :)

  REAL(DFP) :: A(SIZE(Ad))
  INTEGER(I4B) :: IA(SIZE(Ad, 1) + 1), JA(SIZE(Ad)), ii, jj, nnz

  nnz = 0
  IA(1) = 1
  DO ii = 1, SIZE(Ad, 1)
    DO jj = 1, SIZE(Ad, 2)
      IF (Ad(ii, jj) .NE. 0.0_DFP) THEN
        nnz = nnz + 1
        A(nnz) = Ad(ii, jj)
        JA(nnz) = jj
      END IF
    END DO
    IA(ii + 1) = nnz + 1
  END DO
  CALL Initiate(obj=mat, A=A(1:nnz), IA=IA, JA=JA(1:nnz), &
                ncol=SIZE(Ad, 2))
END SUBROUTINE InitiateCSR

END PROGRAM main
