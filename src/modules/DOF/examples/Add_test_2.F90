!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Testing Add (obj_Add2, obj_Add8) with one value for all dofs

PROGRAM main
USE BaseType, ONLY: DOF_
USE DOF_Method, ONLY: Add
USE DOF_Method, ONLY: DEALLOCATE
USE DOF_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DOF_FMT
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: NODES_FMT
USE Test_Method, ONLY: OK
IMPLICIT NONE

! One vector variable "U" with 2 space components and 3 nodes, so
! tdof = 2 and the size of vec is 6.
! NODES_FMT: vec = [u1(1), u2(1), u1(2), u2(2), u1(3), u2(3)]
! DOF_FMT:   vec = [u1(1), u1(2), u1(3), u2(1), u2(2), u2(3)]
TYPE(DOF_) :: objNodes, objDOF
REAL(DFP) :: vec(6)

CALL Initiate(obj=objNodes, tNodes=[3], names=["U"], spacecompo=[2], &
              timecompo=[1], storagefmt=NODES_FMT)
CALL Initiate(obj=objDOF, tNodes=[3], names=["U"], spacecompo=[2], &
              timecompo=[1], storagefmt=DOF_FMT)

! Test 1: obj_Add2, NODES_FMT, vec(all dofs of nodenum) += scale * value
BLOCK
  vec = 1.0_DFP
  CALL Add(vec=vec, obj=objNodes, nodenum=[1, 3], VALUE=2.0_DFP, &
           scale=3.0_DFP)
  CALL OK(isEqual(vec, [7.0_DFP, 7.0_DFP, 1.0_DFP, 1.0_DFP, &
                        7.0_DFP, 7.0_DFP]), &
          "Add2: NODES_FMT")
END BLOCK

! Test 2: obj_Add2, DOF_FMT
BLOCK
  vec = 0.0_DFP
  CALL Add(vec=vec, obj=objDOF, nodenum=[1, 3], VALUE=2.0_DFP, &
           scale=3.0_DFP)
  CALL OK(isEqual(vec, [6.0_DFP, 0.0_DFP, 6.0_DFP, 6.0_DFP, &
                        0.0_DFP, 6.0_DFP]), &
          "Add2: DOF_FMT")
END BLOCK

! Test 3: obj_Add8, one node, NODES_FMT, negative scale
BLOCK
  vec = 0.0_DFP
  CALL Add(vec=vec, obj=objNodes, nodenum=2, VALUE=1.0_DFP, &
           scale=-1.0_DFP)
  CALL OK(isEqual(vec, [0.0_DFP, 0.0_DFP, -1.0_DFP, -1.0_DFP, &
                        0.0_DFP, 0.0_DFP]), &
          "Add8: NODES_FMT")
END BLOCK

! Test 4: obj_Add8, one node, DOF_FMT
BLOCK
  vec = 0.0_DFP
  CALL Add(vec=vec, obj=objDOF, nodenum=2, VALUE=1.0_DFP, &
           scale=-1.0_DFP)
  CALL OK(isEqual(vec, [0.0_DFP, -1.0_DFP, 0.0_DFP, 0.0_DFP, &
                        -1.0_DFP, 0.0_DFP]), &
          "Add8: DOF_FMT")
END BLOCK

! Test 5: obj_Add2 with tdof * size(nodenum) = 1200, more than the
! internal buffer (1024); called twice to reuse the allocated buffer
BLOCK
  TYPE(DOF_) :: obj
  REAL(DFP), ALLOCATABLE :: bigvec(:)
  INTEGER(I4B) :: ii
  CALL Initiate(obj=obj, tNodes=[600], names=["U"], spacecompo=[2], &
                timecompo=[1], storagefmt=NODES_FMT)
  ALLOCATE (bigvec(1200))
  bigvec = 0.0_DFP
  CALL Add(vec=bigvec, obj=obj, nodenum=[(ii, ii=1, 600)], &
           VALUE=1.0_DFP, scale=1.0_DFP)
  CALL Add(vec=bigvec, obj=obj, nodenum=[(ii, ii=1, 600)], &
           VALUE=1.0_DFP, scale=2.0_DFP)
  CALL OK(ALL(ABS(bigvec - 3.0_DFP) .LT. 1.0E-10_DFP), &
          "Add2: large nodenum, NODES_FMT")
  CALL DEALLOCATE(obj)
END BLOCK

! Test 6: same as test 5 with DOF_FMT
BLOCK
  TYPE(DOF_) :: obj
  REAL(DFP), ALLOCATABLE :: bigvec(:)
  INTEGER(I4B) :: ii
  CALL Initiate(obj=obj, tNodes=[600], names=["U"], spacecompo=[2], &
                timecompo=[1], storagefmt=DOF_FMT)
  ALLOCATE (bigvec(1200))
  bigvec = 0.0_DFP
  CALL Add(vec=bigvec, obj=obj, nodenum=[(ii, ii=1, 600)], &
           VALUE=1.0_DFP, scale=1.0_DFP)
  CALL OK(ALL(ABS(bigvec - 1.0_DFP) .LT. 1.0E-10_DFP), &
          "Add2: large nodenum, DOF_FMT")
  CALL DEALLOCATE(obj)
END BLOCK

CALL DEALLOCATE(objNodes)
CALL DEALLOCATE(objDOF)

CONTAINS

PURE FUNCTION isEqual(a, b) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(:)
  REAL(DFP), INTENT(IN) :: b(:)
  LOGICAL :: ans
  ans = SIZE(a) .EQ. SIZE(b)
  IF (.NOT. ans) RETURN
  ans = MAXVAL(ABS(a - b)) .LT. 1.0E-10_DFP
END FUNCTION isEqual

END PROGRAM main
