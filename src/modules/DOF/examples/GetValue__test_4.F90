!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: GetValue_ for all dofs at a node or at a list of nodes
!
! Description:
!   Two physical variables: V (2 space components) and P (scalar), each
!   with 3 nodes. Degrees of freedom: 1 = Vx, 2 = Vy, 3 = P.
!   Each entry of val is 10 * node + idof.
!   - GetValue_(v, tsize, val, obj, nodenum): all dofs at one node.
!   - GetValue_(v, tsize, val, obj, nodenum, ivar): dofs of one
!     physical variable at one node.
!   - GetValue_(v, tsize, val, obj, nodenum(:)): all dofs at a list of
!     nodes. The order of v follows the storage format of obj.

PROGRAM main
USE BaseType, ONLY: DOF_
USE DOF_Method, ONLY: DEALLOCATE
USE DOF_Method, ONLY: GetValue_
USE DOF_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DOF_FMT
USE GlobalData, ONLY: I4B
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

! Test 1: all dofs at one node
BLOCK
  REAL(DFP) :: v(10)
  INTEGER(I4B) :: tsize
  CALL GetValue_(v=v, tsize=tsize, val=valD, obj=dofD, nodenum=2_I4B)
  CALL OK(tsize .EQ. 3, "one node, DOF_FMT: tsize")
  CALL OK(ALL(v(1:tsize) .EQ. [21, 22, 23]), "one node, DOF_FMT: v")
  CALL GetValue_(v=v, tsize=tsize, val=valN, obj=dofN, nodenum=2_I4B)
  CALL OK(tsize .EQ. 3, "one node, NODES_FMT: tsize")
  CALL OK(ALL(v(1:tsize) .EQ. [21, 22, 23]), "one node, NODES_FMT: v")
END BLOCK

! Test 2: dofs of one physical variable at one node
BLOCK
  REAL(DFP) :: v(10)
  INTEGER(I4B) :: tsize
  CALL GetValue_(v=v, tsize=tsize, val=valD, obj=dofD, nodenum=2_I4B, &
                 ivar=1_I4B)
  CALL OK(tsize .EQ. 2, "ivar=1, DOF_FMT: tsize")
  CALL OK(ALL(v(1:tsize) .EQ. [21, 22]), "ivar=1, DOF_FMT: v")
  CALL GetValue_(v=v, tsize=tsize, val=valN, obj=dofN, nodenum=3_I4B, &
                 ivar=2_I4B)
  CALL OK(tsize .EQ. 1, "ivar=2, NODES_FMT: tsize")
  CALL OK(v(1) .EQ. 33, "ivar=2, NODES_FMT: v")
END BLOCK

! Test 3: all dofs at a list of nodes, NODES_FMT object (node by node)
BLOCK
  REAL(DFP) :: v(10)
  INTEGER(I4B) :: tsize
  CALL GetValue_(v=v, tsize=tsize, val=valN, obj=dofN, &
                 nodenum=[3_I4B, 1_I4B])
  CALL OK(tsize .EQ. 6, "node list, NODES_FMT: tsize")
  CALL OK(ALL(v(1:tsize) .EQ. [31, 32, 33, 11, 12, 13]), &
          "node list, NODES_FMT: v")
END BLOCK

! Test 4: all dofs at a list of nodes, DOF_FMT object (dof by dof)
BLOCK
  REAL(DFP) :: v(10)
  INTEGER(I4B) :: tsize
  CALL GetValue_(v=v, tsize=tsize, val=valD, obj=dofD, &
                 nodenum=[3_I4B, 1_I4B])
  CALL OK(tsize .EQ. 6, "node list, DOF_FMT: tsize")
  CALL OK(ALL(v(1:tsize) .EQ. [31, 11, 32, 12, 33, 13]), &
          "node list, DOF_FMT: v")
END BLOCK

CALL DEALLOCATE (dofD)
CALL DEALLOCATE (dofN)
END PROGRAM main
