!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: GetValue(v, val, obj, idof, force3D) returns a 2D array
!
! Description:
!   Two physical variables: V (2 space components) and P (scalar), each
!   with 3 nodes. Degrees of freedom: 1 = Vx, 2 = Vy, 3 = P.
!   Each entry of val is 10 * node + idof.
!   v(i, j) is the value of idof(i) at node j.
!   With force3D = .TRUE. a 2-component vector gets a third row of
!   zeros. With force3D = .FALSE. it keeps two rows (test 5, #727).

PROGRAM main
USE BaseType, ONLY: DOF_
USE DOF_Method, ONLY: DEALLOCATE
USE DOF_Method, ONLY: GetValue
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

! Test 1: DOF_FMT object, V components without force3D
BLOCK
  REAL(DFP), ALLOCATABLE :: v(:, :)
  CALL GetValue(v=v, val=valD, obj=dofD, idof=[1_I4B, 2_I4B])
  CALL OK(ALL(SHAPE(v) .EQ. [2, 3]), "DOF_FMT: shape")
  CALL OK(ALL(v(1, :) .EQ. [11, 21, 31]), "DOF_FMT: row 1")
  CALL OK(ALL(v(2, :) .EQ. [12, 22, 32]), "DOF_FMT: row 2")
END BLOCK

! Test 2: NODES_FMT object, V components without force3D
BLOCK
  REAL(DFP), ALLOCATABLE :: v(:, :)
  CALL GetValue(v=v, val=valN, obj=dofN, idof=[1_I4B, 2_I4B])
  CALL OK(ALL(SHAPE(v) .EQ. [2, 3]), "NODES_FMT: shape")
  CALL OK(ALL(v(1, :) .EQ. [11, 21, 31]), "NODES_FMT: row 1")
  CALL OK(ALL(v(2, :) .EQ. [12, 22, 32]), "NODES_FMT: row 2")
END BLOCK

! Test 3: scalar P gives one row
BLOCK
  REAL(DFP), ALLOCATABLE :: v(:, :)
  CALL GetValue(v=v, val=valD, obj=dofD, idof=[3_I4B])
  CALL OK(ALL(SHAPE(v) .EQ. [1, 3]), "scalar: shape")
  CALL OK(ALL(v(1, :) .EQ. [13, 23, 33]), "scalar: row 1")
END BLOCK

! Test 4: force3D = .TRUE. adds a row of zeros
BLOCK
  REAL(DFP), ALLOCATABLE :: v(:, :)
  CALL GetValue(v=v, val=valN, obj=dofN, idof=[1_I4B, 2_I4B], &
                force3D=.TRUE._LGT)
  CALL OK(ALL(SHAPE(v) .EQ. [3, 3]), "force3D true: shape")
  CALL OK(ALL(v(1, :) .EQ. [11, 21, 31]), "force3D true: row 1")
  CALL OK(ALL(v(2, :) .EQ. [12, 22, 32]), "force3D true: row 2")
  CALL OK(ALL(v(3, :) .EQ. 0), "force3D true: row 3 is zero")
END BLOCK

! Test 5: force3D = .FALSE. keeps two rows
BLOCK
  REAL(DFP), ALLOCATABLE :: v(:, :)
  CALL GetValue(v=v, val=valD, obj=dofD, idof=[1_I4B, 2_I4B], &
                force3D=.FALSE._LGT)
  CALL OK(ALL(SHAPE(v) .EQ. [2, 3]), "force3D false: shape")
END BLOCK

CALL DEALLOCATE (dofD)
CALL DEALLOCATE (dofN)
END PROGRAM main
