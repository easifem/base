!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: GetValue_(v, tsize, val, obj, idof, storageFMT) at all nodes
!
! Description:
!   Two physical variables: V (2 space components) and P (scalar), each
!   with 3 nodes. Degrees of freedom: 1 = Vx, 2 = Vy, 3 = P.
!   Each entry of val is 10 * node + idof.
!   Extracts dofs [1, 3] at all nodes into a buffer v.
!   Test 4 (DOF_FMT object, DOF_FMT result) is last because it fails
!   with the current code.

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

! Test 1: DOF_FMT object, values returned in NODES_FMT
BLOCK
  REAL(DFP) :: v(10)
  INTEGER(I4B) :: tsize
  CALL GetValue_(v=v, tsize=tsize, val=valD, obj=dofD, &
                 idof=[1_I4B, 3_I4B], storageFMT=NODES_FMT)
  CALL OK(tsize .EQ. 6, "DOF_FMT to NODES_FMT: tsize")
  CALL OK(ALL(v(1:tsize) .EQ. [11, 13, 21, 23, 31, 33]), &
          "DOF_FMT to NODES_FMT: v")
END BLOCK

! Test 2: NODES_FMT object, values returned in NODES_FMT
BLOCK
  REAL(DFP) :: v(10)
  INTEGER(I4B) :: tsize
  CALL GetValue_(v=v, tsize=tsize, val=valN, obj=dofN, &
                 idof=[1_I4B, 3_I4B], storageFMT=NODES_FMT)
  CALL OK(tsize .EQ. 6, "NODES_FMT to NODES_FMT: tsize")
  CALL OK(ALL(v(1:tsize) .EQ. [11, 13, 21, 23, 31, 33]), &
          "NODES_FMT to NODES_FMT: v")
END BLOCK

! Test 3: NODES_FMT object, values returned in DOF_FMT
BLOCK
  REAL(DFP) :: v(10)
  INTEGER(I4B) :: tsize
  CALL GetValue_(v=v, tsize=tsize, val=valN, obj=dofN, &
                 idof=[1_I4B, 3_I4B], storageFMT=DOF_FMT)
  CALL OK(tsize .EQ. 6, "NODES_FMT to DOF_FMT: tsize")
  CALL OK(ALL(v(1:tsize) .EQ. [11, 21, 31, 13, 23, 33]), &
          "NODES_FMT to DOF_FMT: v")
END BLOCK

! Test 4: DOF_FMT object, values returned in DOF_FMT
BLOCK
  REAL(DFP) :: v(10)
  INTEGER(I4B) :: tsize
  CALL GetValue_(v=v, tsize=tsize, val=valD, obj=dofD, &
                 idof=[1_I4B, 3_I4B], storageFMT=DOF_FMT)
  CALL OK(tsize .EQ. 6, "DOF_FMT to DOF_FMT: tsize")
  CALL OK(ALL(v(1:tsize) .EQ. [11, 21, 31, 13, 23, 33]), &
          "DOF_FMT to DOF_FMT: v")
END BLOCK

CALL DEALLOCATE (dofD)
CALL DEALLOCATE (dofN)
END PROGRAM main
