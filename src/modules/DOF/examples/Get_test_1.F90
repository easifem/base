!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Get(val, obj, idof, StorageFMT [, nodenum]) function form
!
! Description:
!   Two physical variables: V (2 space components) and P (scalar), each
!   with 3 nodes. Degrees of freedom: 1 = Vx, 2 = Vy, 3 = P.
!   Each entry of val is 10 * node + idof.
!   Get with nodenum returns the dofs at those nodes; Get without
!   nodenum returns the dofs at all nodes.

PROGRAM main
USE BaseType, ONLY: DOF_
USE DOF_Method, ONLY: DEALLOCATE
USE DOF_Method, ONLY: Get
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

! Test 1: Get with nodenum, DOF_FMT object, NODES_FMT result
BLOCK
  REAL(DFP), ALLOCATABLE :: v(:)
  v = Get(val=valD, obj=dofD, idof=[1_I4B, 3_I4B], &
          StorageFMT=NODES_FMT, nodenum=[3_I4B, 1_I4B])
  CALL OK(SIZE(v) .EQ. 4, "Get with nodenum: size")
  CALL OK(ALL(v .EQ. [31, 33, 11, 13]), "Get with nodenum: v")
END BLOCK

! Test 2: Get with nodenum, NODES_FMT object, DOF_FMT result
BLOCK
  REAL(DFP), ALLOCATABLE :: v(:)
  v = Get(val=valN, obj=dofN, idof=[1_I4B, 3_I4B], &
          StorageFMT=DOF_FMT, nodenum=[3_I4B, 1_I4B])
  CALL OK(SIZE(v) .EQ. 4, "Get with nodenum, DOF_FMT: size")
  CALL OK(ALL(v .EQ. [31, 11, 33, 13]), "Get with nodenum, DOF_FMT: v")
END BLOCK

! Test 3: Get at all nodes, NODES_FMT object, DOF_FMT result
BLOCK
  REAL(DFP), ALLOCATABLE :: v(:)
  v = Get(val=valN, obj=dofN, idof=[1_I4B, 3_I4B], StorageFMT=DOF_FMT)
  CALL OK(SIZE(v) .EQ. 6, "Get all nodes: size")
  CALL OK(ALL(v .EQ. [11, 21, 31, 13, 23, 33]), "Get all nodes: v")
END BLOCK

! Test 4: Get at all nodes, DOF_FMT object, NODES_FMT result
BLOCK
  REAL(DFP), ALLOCATABLE :: v(:)
  v = Get(val=valD, obj=dofD, idof=[2_I4B], StorageFMT=NODES_FMT)
  CALL OK(SIZE(v) .EQ. 3, "Get all nodes, one dof: size")
  CALL OK(ALL(v .EQ. [12, 22, 32]), "Get all nodes, one dof: v")
END BLOCK

CALL DEALLOCATE (dofD)
CALL DEALLOCATE (dofN)
END PROGRAM main
