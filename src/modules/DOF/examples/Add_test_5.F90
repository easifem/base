!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Testing Add with many nodes and several space or time
! components (obj_Add6, obj_Add7)
!
! The number of locations is SIZE(nodenum) times the number of
! components. It is larger than the 1024-entry scratch buffer.

PROGRAM main
USE BaseType, ONLY: DOF_
USE DOF_Method, ONLY: Add
USE DOF_Method, ONLY: DEALLOCATE
USE DOF_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: NODES_FMT
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: ii

! Test 1: obj_Add7, 1100 nodes and 3 space components, so 3300
! locations. One variable "V" with 3 space and 1 time component, so
! tdof = 3. NODES_FMT: location of (node, idof) is (node - 1) * 3 + idof
BLOCK
  TYPE(DOF_) :: obj
  REAL(DFP), ALLOCATABLE :: vec(:)
  CALL Initiate(obj=obj, tNodes=[1100], names=["V"], spacecompo=[3], &
                timecompo=[1], storagefmt=NODES_FMT)
  ALLOCATE (vec(3300))
  vec = 0.0_DFP
  CALL Add(vec=vec, obj=obj, nodenum=[(ii, ii=1, 1100)], &
           VALUE=[(REAL(ii, DFP), ii=1, 3300)], scale=1.0_DFP, &
           ivar=1, spacecompo=[1, 2, 3], timecompo=1)
  CALL OK(ALL(ABS(vec - [(REAL(ii, DFP), ii=1, 3300)]) &
              .LT. 1.0E-10_DFP), "Add7: 1100 nodes, 3 space components")
  CALL DEALLOCATE(obj)
END BLOCK

! Test 2 and 3: one variable "U" on 600 nodes with 2 space and 2 time
! components. idof = spacecompo + (timecompo - 1) * 2, so tdof = 4.
! NODES_FMT: location of (node, idof) is (node - 1) * 4 + idof
BLOCK
  TYPE(DOF_) :: obj
  REAL(DFP), ALLOCATABLE :: vec(:)
  INTEGER(I4B) :: loc1(600), loc2(600)

  CALL Initiate(obj=obj, tNodes=[600], names=["U"], spacecompo=[2], &
                timecompo=[2], storagefmt=NODES_FMT)
  ALLOCATE (vec(2400))

  ! Test 2: obj_Add6, spacecompo = 1 and timecompo = [1, 2], so idof is
  ! [1, 3]; 600 * 2 = 1200 locations
  vec = 0.0_DFP
  CALL Add(vec=vec, obj=obj, nodenum=[(ii, ii=1, 600)], &
           VALUE=[1.0_DFP], scale=1.0_DFP, ivar=1, spacecompo=1, &
           timecompo=[1, 2])
  loc1 = [((ii - 1) * 4 + 1, ii=1, 600)]
  loc2 = [((ii - 1) * 4 + 3, ii=1, 600)]
  CALL OK(ABS(SUM(vec) - 1200.0_DFP) .LT. 1.0E-10_DFP .AND. &
          ALL(ABS(vec(loc1) - 1.0_DFP) .LT. 1.0E-10_DFP) .AND. &
          ALL(ABS(vec(loc2) - 1.0_DFP) .LT. 1.0E-10_DFP), &
          "Add6: 600 nodes, 2 time components")

  ! Test 3: obj_Add7, spacecompo = [1, 2] and timecompo = 1, so idof is
  ! [1, 2]; value goes node by node, so vec(loc1) = 2n - 1 and
  ! vec(loc2) = 2n at node n
  vec = 0.0_DFP
  CALL Add(vec=vec, obj=obj, nodenum=[(ii, ii=1, 600)], &
           VALUE=[(REAL(ii, DFP), ii=1, 1200)], scale=1.0_DFP, ivar=1, &
           spacecompo=[1, 2], timecompo=1)
  loc2 = [((ii - 1) * 4 + 2, ii=1, 600)]
  CALL OK(ALL(ABS(vec(loc1) - [(REAL(2 * ii - 1, DFP), ii=1, 600)]) &
              .LT. 1.0E-10_DFP) .AND. &
          ALL(ABS(vec(loc2) - [(REAL(2 * ii, DFP), ii=1, 600)]) &
              .LT. 1.0E-10_DFP) .AND. &
          ABS(SUM(vec) - 720600.0_DFP) .LT. 1.0E-8_DFP, &
          "Add7: 600 nodes, 2 space components")

  CALL DEALLOCATE(obj)
END BLOCK

END PROGRAM main
