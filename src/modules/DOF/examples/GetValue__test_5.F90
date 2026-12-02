!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: GetValue_ for one dof at a list of nodes or at all nodes
!
! Description:
!   Two physical variables: V (2 space components) and P (scalar), each
!   with 3 nodes. Degrees of freedom: 1 = Vx, 2 = Vy, 3 = P.
!   Each entry of val is 10 * node + idof.
!   - GetValue_(v, tsize, val, obj, idof, nodenum(:)): one global dof
!     at a list of nodes.
!   - GetValue_(v, tsize, val, obj, idof, isidof): one global dof at
!     all nodes; isidof only selects this version.

PROGRAM main
USE BaseType, ONLY: DOF_
USE DOF_Method, ONLY: DEALLOCATE
USE DOF_Method, ONLY: GetValue_
USE DOF_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DOF_FMT
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: NODES_FMT
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(DOF_) :: dofD, dofN
REAL(DFP), PARAMETER :: valD(9) = [11.0_DFP, 21.0_DFP, 31.0_DFP, &
                                   12.0_DFP, 22.0_DFP, 32.0_DFP, &
                                   13.0_DFP, 23.0_DFP, 33.0_DFP]
REAL(DFP), PARAMETER :: valN(9) = [11.0_DFP, 12.0_DFP, 13.0_DFP, &
                                   21.0_DFP, 22.0_DFP, 23.0_DFP, &
                                   31.0_DFP, 32.0_DFP, 33.0_DFP]

CALL Initiate(obj=dofD, tNodes=[3_I4B, 3_I4B], names=["V", "P"], &
              spacecompo=[2_I4B, -1_I4B], timecompo=[1_I4B, 1_I4B], &
              storagefmt=DOF_FMT)
CALL Initiate(obj=dofN, tNodes=[3_I4B, 3_I4B], names=["V", "P"], &
              spacecompo=[2_I4B, -1_I4B], timecompo=[1_I4B, 1_I4B], &
              storagefmt=NODES_FMT)

! Test 1: one dof at a list of nodes
BLOCK
  REAL(DFP) :: v(10)
  INTEGER(I4B) :: tsize
  CALL GetValue_(v=v, tsize=tsize, val=valD, obj=dofD, idof=2_I4B, &
                 nodenum=[3_I4B, 1_I4B])
  CALL OK(tsize .EQ. 2, "node list, DOF_FMT: tsize")
  CALL OK(ALL(v(1:tsize) .EQ. [32, 12]), "node list, DOF_FMT: v")
  CALL GetValue_(v=v, tsize=tsize, val=valN, obj=dofN, idof=2_I4B, &
                 nodenum=[3_I4B, 1_I4B])
  CALL OK(tsize .EQ. 2, "node list, NODES_FMT: tsize")
  CALL OK(ALL(v(1:tsize) .EQ. [32, 12]), "node list, NODES_FMT: v")
END BLOCK

! Test 2: one dof at all nodes
BLOCK
  REAL(DFP) :: v(10)
  INTEGER(I4B) :: tsize
  CALL GetValue_(v=v, tsize=tsize, val=valD, obj=dofD, idof=2_I4B, &
                 isidof=.TRUE._LGT)
  CALL OK(tsize .EQ. 3, "all nodes, DOF_FMT: tsize")
  CALL OK(ALL(v(1:tsize) .EQ. [12, 22, 32]), "all nodes, DOF_FMT: v")
  CALL GetValue_(v=v, tsize=tsize, val=valN, obj=dofN, idof=3_I4B, &
                 isidof=.TRUE._LGT)
  CALL OK(tsize .EQ. 3, "all nodes, NODES_FMT: tsize")
  CALL OK(ALL(v(1:tsize) .EQ. [13, 23, 33]), "all nodes, NODES_FMT: v")
END BLOCK

CALL DEALLOCATE (dofD)
CALL DEALLOCATE (dofN)
END PROGRAM main
