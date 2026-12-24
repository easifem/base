!> author: Vikas Sharma, Ph. D.
! date: 2026-12-24
! summary: Use several degrees of freedom at each node
!
! The mesh has three nodes and two elements. Each node has the two
! components U1 and U2 of a displacement, so the matrix has six rows. There
! are two ways to number the rows:
!
!   FMT_NODES: U1 U2 of node 1, U1 U2 of node 2, U1 U2 of node 3
!   FMT_DOF:   U1 of the nodes 1 2 3, then U2 of the nodes 1 2 3
!
! The DOF_ object stores this choice. The other routines then work with node
! numbers, and find the rows and the columns.
!
! It only shows the output of the routines. It is not a test.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE BaseType, ONLY: DOF_
USE CSRMatrix_Method, ONLY: Add
USE CSRMatrix_Method, ONLY: Convert
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: GetValue
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: SetSparsity
USE Display_Method, ONLY: Display
USE DOF_Method, ONLY: DEALLOCATE
USE DOF_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: FMT_DOF
USE GlobalData, ONLY: FMT_NODES
USE GlobalData, ONLY: I4B
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: tNodes = 3  ! number of nodes
INTEGER(I4B), PARAMETER :: tdof = 2  ! degrees of freedom of a node
INTEGER(I4B), PARAMETER :: n = tNodes * tdof  ! number of rows

TYPE(CSRMatrix_) :: mat
REAL(DFP) :: ke(4, 4), val

! The element matrix in FMT_DOF: first U1 of the two nodes, then U2. The
! stiffness is 1 for U1 and 10 for U2. The coupling of the two is 0.5.
ke(1, :) = [1.0_DFP, -1.0_DFP, 0.5_DFP, -0.5_DFP]
ke(2, :) = [-1.0_DFP, 1.0_DFP, -0.5_DFP, 0.5_DFP]
ke(3, :) = [0.5_DFP, -0.5_DFP, 10.0_DFP, -10.0_DFP]
ke(4, :) = [-0.5_DFP, 0.5_DFP, -10.0_DFP, 10.0_DFP]

CALL Display("## Step 1: a matrix in FMT_NODES")

CALL Assemble(mat, FMT_NODES)
CALL Show(mat, "rows: U1 U2 of node 1, U1 U2 of node 2, ...")

CALL Display("## Step 2: read a value by node and degree of freedom")

! The row is U2 of node 1, and the column is U1 of node 2
CALL GetValue(obj=mat, iNodeNum=1_I4B, jNodeNum=2_I4B, iDOF=2_I4B, &
              jDOF=1_I4B, VALUE=val)
CALL Display(val=val, msg="value = ")

CALL Display("## Step 3: the same matrix in FMT_DOF")

CALL Assemble(mat, FMT_DOF)
CALL Show(mat, "rows: U1 of all nodes, then U2 of all nodes")

! The node numbers are the same, so the call does not change
CALL GetValue(obj=mat, iNodeNum=1_I4B, jNodeNum=2_I4B, iDOF=2_I4B, &
              jDOF=1_I4B, VALUE=val)
CALL Display(val=val, msg="value = ")

CALL DEALLOCATE(mat)

CONTAINS

! Make the matrix with the given numbering of the rows
SUBROUTINE Assemble(obj, storageFMT)
  TYPE(CSRMatrix_), INTENT(INOUT) :: obj
  INTEGER(I4B), INTENT(IN) :: storageFMT
  TYPE(DOF_) :: dofobj
  INTEGER(I4B) :: con(2), iel, ii

  ! One variable U with two space components and one time component
  CALL Initiate(obj=dofobj, tNodes=[tNodes], names=["U"], &
                spacecompo=[tdof], timecompo=[1_I4B], &
                storageFMT=storageFMT)

  ! The rows and the columns have the same degrees of freedom
  CALL Initiate(obj=obj, nrow=n, ncol=n, idof=dofobj, jdof=dofobj)

  ! row and col are node numbers. The routine adds all degrees of freedom
  ! of these nodes.
  DO iel = 1, tNodes - 1
    con = [iel, iel + 1]
    DO ii = 1, SIZE(con)
      CALL SetSparsity(obj=obj, row=con(ii), col=con)
    END DO
  END DO
  CALL SetSparsity(obj)

  ! storageFMT is the format of ke here. The routine converts it to the
  ! format of the matrix.
  DO iel = 1, tNodes - 1
    con = [iel, iel + 1]
    CALL Add(obj=obj, nodenum=con, VALUE=ke, scale=1.0_DFP, &
             storageFMT=FMT_DOF)
  END DO

  CALL DEALLOCATE(dofobj)
END SUBROUTINE Assemble

SUBROUTINE Show(obj, msg)
  TYPE(CSRMatrix_), INTENT(IN) :: obj
  CHARACTER(*), INTENT(IN) :: msg
  REAL(DFP), ALLOCATABLE :: dense(:, :)

  CALL Convert(To=dense, From=obj)
  CALL Display(val=dense, msg=msg)
END SUBROUTINE Show

END PROGRAM main
