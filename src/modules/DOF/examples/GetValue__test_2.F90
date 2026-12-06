!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: GetValue_(v, val, nrow, ncol, obj, idof, force3D)
!
! Description:
!   Two physical variables: V (2 space components) and P (scalar), each
!   with 3 nodes. Degrees of freedom: 1 = Vx, 2 = Vy, 3 = P.
!   Each entry of val is 10 * node + idof.
!   v(i, j) is the value of idof(i) at node j; only v(1:nrow, 1:ncol)
!   is written. With force3D = .TRUE. the third row is set to zero;
!   with force3D = .FALSE. nrow stays 2 (tests 3 and 4, #727).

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

! Test 1: DOF_FMT object, V components
BLOCK
  REAL(DFP) :: v(3, 5)
  INTEGER(I4B) :: nrow, ncol
  CALL GetValue_(v=v, val=valD, nrow=nrow, ncol=ncol, obj=dofD, &
                 idof=[1_I4B, 2_I4B])
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 3, "DOF_FMT: nrow, ncol")
  CALL OK(ALL(v(1, 1:ncol) .EQ. [11, 21, 31]), "DOF_FMT: row 1")
  CALL OK(ALL(v(2, 1:ncol) .EQ. [12, 22, 32]), "DOF_FMT: row 2")
END BLOCK

! Test 2: NODES_FMT object, V components
BLOCK
  REAL(DFP) :: v(3, 5)
  INTEGER(I4B) :: nrow, ncol
  CALL GetValue_(v=v, val=valN, nrow=nrow, ncol=ncol, obj=dofN, &
                 idof=[1_I4B, 2_I4B])
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 3, "NODES_FMT: nrow, ncol")
  CALL OK(ALL(v(1, 1:ncol) .EQ. [11, 21, 31]), "NODES_FMT: row 1")
  CALL OK(ALL(v(2, 1:ncol) .EQ. [12, 22, 32]), "NODES_FMT: row 2")
END BLOCK

! Test 3: force3D = .FALSE. keeps nrow = 2
BLOCK
  REAL(DFP) :: v(3, 5)
  INTEGER(I4B) :: nrow, ncol
  CALL GetValue_(v=v, val=valN, nrow=nrow, ncol=ncol, obj=dofN, &
                 idof=[1_I4B, 2_I4B], force3D=.FALSE._LGT)
  CALL OK(nrow .EQ. 2, "force3D false: nrow")
END BLOCK

! Test 4: force3D = .TRUE. gives nrow = 3 and a third row of zeros
BLOCK
  REAL(DFP) :: v(3, 5)
  INTEGER(I4B) :: nrow, ncol
  v = -1.0_DFP
  CALL GetValue_(v=v, val=valN, nrow=nrow, ncol=ncol, obj=dofN, &
                 idof=[1_I4B, 2_I4B], force3D=.TRUE._LGT)
  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 3, "force3D true: nrow, ncol")
  CALL OK(ALL(v(1, 1:ncol) .EQ. [11, 21, 31]), "force3D true: row 1")
  CALL OK(ALL(v(3, 1:ncol) .EQ. 0), "force3D true: row 3 is zero")
END BLOCK

CALL DEALLOCATE (dofD)
CALL DEALLOCATE (dofN)
END PROGRAM main
