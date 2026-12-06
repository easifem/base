!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Add_ converts an element matrix with different row and column dofs
!
! Description:
!   The rows of the matrix belong to U with two space components, the
!   columns to P with one component, on two nodes. The matrix is 4 by 2
!   with a full pattern and FMT_NODES storage. An element matrix given
!   in FMT_DOF (obj_Add_1) must be converted into m2 with 2 dofs per
!   node for the rows and 1 dof per node for the columns.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE BaseType, ONLY: DOF_
USE CSRMatrix_Method, ONLY: Add_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE DOF_Method, ONLY: DEALLOCATE
USE DOF_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: FMT_DOF
USE GlobalData, ONLY: FMT_NODES
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: nns = 2, nrow = 4, ncol = 2
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: ke(nrow, ncol) = RESHAPE([ &
                        11.0_DFP, 12.0_DFP, &
                        21.0_DFP, 22.0_DFP, &
                        31.0_DFP, 32.0_DFP, &
                        41.0_DFP, 42.0_DFP], &
                        [nrow, ncol], ORDER=[2, 1])
!! element matrix node by node, rows (U1, U2) of nodes 1, 2
TYPE(CSRMatrix_) :: mat
TYPE(DOF_) :: idof, jdof

CALL Initiate(obj=idof, tNodes=[nns], names=['U'], spacecompo=[2], &
              timecompo=[1], storageFMT=FMT_NODES)
CALL Initiate(obj=jdof, tNodes=[nns], names=['P'], spacecompo=[1], &
              timecompo=[1], storageFMT=FMT_NODES)
CALL InitiateFull(mat, idof, jdof)

! Test 1: element matrix in FMT_DOF, rows converted with 2 dofs
BLOCK
  REAL(DFP) :: kd(nrow, ncol), m2(nrow, ncol)
  INTEGER(I4B) :: row(nrow), col(ncol), m2_nrow, m2_ncol, nr, nc

  ! rows dof by dof: U1 of nodes 1, 2, then U2 of nodes 1, 2
  kd = ke([1, 3, 2, 4], :)
  mat%A = 0.0_DFP
  CALL Add_(obj=mat, nodenum=[1, 2], VALUE=kd, scale=1.0_DFP, &
            storageFMT=FMT_DOF, m2=m2, m2_nrow=m2_nrow, m2_ncol=m2_ncol, &
            row=row, col=col, nrow=nr, ncol=nc)
  CALL OK(MAXVAL(ABS(ToDense(mat) - ke)) .LT. tol, &
          "obj_Add_1: 4 by 2 element matrix in FMT_DOF")
  CALL OK(m2_nrow .EQ. nrow .AND. m2_ncol .EQ. ncol, &
          "obj_Add_1: m2_nrow, m2_ncol")
  CALL OK(nr .EQ. nrow .AND. nc .EQ. ncol, "obj_Add_1: nrow, ncol")
END BLOCK

CALL DEALLOCATE(mat)
CALL DEALLOCATE(idof)
CALL DEALLOCATE(jdof)

CONTAINS

! CSR matrix with a full pattern and zero values
SUBROUTINE InitiateFull(amat, adof, bdof)
  TYPE(CSRMatrix_), INTENT(INOUT) :: amat
  TYPE(DOF_), INTENT(IN) :: adof, bdof

  INTEGER(I4B) :: irow, icol

  CALL Initiate(obj=amat, ncol=ncol, nrow=nrow, idof=adof, jdof=bdof, &
                nnz=nrow * ncol)
  DO irow = 1, nrow + 1
    amat%csr%IA(irow) = (irow - 1) * ncol + 1
  END DO
  DO irow = 1, nrow
    DO icol = 1, ncol
      amat%csr%JA((irow - 1) * ncol + icol) = icol
    END DO
  END DO
  amat%A = 0.0_DFP
END SUBROUTINE InitiateFull

! Dense copy of a CSR matrix
FUNCTION ToDense(amat) RESULT(ans)
  TYPE(CSRMatrix_), INTENT(IN) :: amat
  REAL(DFP) :: ans(nrow, ncol)

  INTEGER(I4B) :: irow, kk

  ans = 0.0_DFP
  DO irow = 1, nrow
    DO kk = amat%csr%IA(irow), amat%csr%IA(irow + 1) - 1
      ans(irow, amat%csr%JA(kk)) = amat%A(kk)
    END DO
  END DO
END FUNCTION ToDense

END PROGRAM main
