!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Testing Add for one degree of freedom (obj_Add3, obj_Add4,
! obj_Add5, obj_Add9, obj_Add10, obj_Add11)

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

! Two physical variables on 3 nodes: scalar "P" and vector "V" with
! 2 space components. Global dofs: 1 = P, 2 = V1, 3 = V2, so tdof = 3
! and the size of vec is 9.
! NODES_FMT: location of (node, idof) is (node - 1) * 3 + idof
! DOF_FMT:   location of (node, idof) is (idof - 1) * 3 + node
TYPE(DOF_) :: objNodes, objDOF
REAL(DFP) :: vec(9)

CALL Initiate(obj=objNodes, tNodes=[3, 3], names=["P", "V"], &
              spacecompo=[-1, 2], timecompo=[1, 1], storagefmt=NODES_FMT)
CALL Initiate(obj=objDOF, tNodes=[3, 3], names=["P", "V"], &
              spacecompo=[-1, 2], timecompo=[1, 1], storagefmt=DOF_FMT)

! Test 1: obj_Add3, global idof, NODES_FMT, one value per node
BLOCK
  vec = 0.0_DFP
  CALL Add(vec=vec, obj=objNodes, nodenum=[1, 3], &
           VALUE=[1.0_DFP, 2.0_DFP], scale=1.0_DFP, idof=3)
  CALL OK(isEqual(vec, expect([3, 9], [1.0_DFP, 2.0_DFP])), &
          "Add3: NODES_FMT")
END BLOCK

! Test 2: obj_Add3, one value for all nodes
BLOCK
  vec = 0.0_DFP
  CALL Add(vec=vec, obj=objNodes, nodenum=[2, 3], VALUE=[4.0_DFP], &
           scale=1.0_DFP, idof=1)
  CALL OK(isEqual(vec, expect([4, 7], [4.0_DFP, 4.0_DFP])), &
          "Add3: NODES_FMT, size(value) = 1")
END BLOCK

! Test 3: obj_Add3, DOF_FMT, adds to existing values
BLOCK
  vec = 0.0_DFP
  vec(7) = 1.0_DFP
  CALL Add(vec=vec, obj=objDOF, nodenum=[1, 3], &
           VALUE=[1.0_DFP, 2.0_DFP], scale=2.0_DFP, idof=3)
  CALL OK(isEqual(vec, expect([7, 9], [3.0_DFP, 4.0_DFP])), &
          "Add3: DOF_FMT")
END BLOCK

! Test 4: obj_Add4, local idof 2 of variable 2 is global idof 3
BLOCK
  vec = 0.0_DFP
  CALL Add(vec=vec, obj=objNodes, nodenum=[1, 3], &
           VALUE=[1.0_DFP, 2.0_DFP], scale=1.0_DFP, ivar=2, idof=2)
  CALL OK(isEqual(vec, expect([3, 9], [1.0_DFP, 2.0_DFP])), &
          "Add4: NODES_FMT")
  vec = 0.0_DFP
  CALL Add(vec=vec, obj=objDOF, nodenum=[1, 3], &
           VALUE=[1.0_DFP, 2.0_DFP], scale=1.0_DFP, ivar=2, idof=2)
  CALL OK(isEqual(vec, expect([7, 9], [1.0_DFP, 2.0_DFP])), &
          "Add4: DOF_FMT")
END BLOCK

! Test 5: obj_Add5, (ivar=2, spacecompo=1, timecompo=1) is global idof 2
BLOCK
  vec = 0.0_DFP
  CALL Add(vec=vec, obj=objNodes, nodenum=[3], VALUE=[7.0_DFP], &
           scale=1.0_DFP, ivar=2, spacecompo=1, timecompo=1)
  CALL OK(isEqual(vec, expect([8], [7.0_DFP])), "Add5: NODES_FMT")
  vec = 0.0_DFP
  CALL Add(vec=vec, obj=objDOF, nodenum=[3], VALUE=[7.0_DFP], &
           scale=1.0_DFP, ivar=2, spacecompo=1, timecompo=1)
  CALL OK(isEqual(vec, expect([6], [7.0_DFP])), "Add5: DOF_FMT")
END BLOCK

! Test 6: obj_Add9, one node and global idof
BLOCK
  vec = 0.0_DFP
  CALL Add(vec=vec, obj=objNodes, nodenum=2, VALUE=3.0_DFP, &
           scale=2.0_DFP, idof=1)
  CALL OK(isEqual(vec, expect([4], [6.0_DFP])), "Add9: NODES_FMT")
  vec = 0.0_DFP
  CALL Add(vec=vec, obj=objDOF, nodenum=2, VALUE=3.0_DFP, &
           scale=2.0_DFP, idof=1)
  CALL OK(isEqual(vec, expect([2], [6.0_DFP])), "Add9: DOF_FMT")
END BLOCK

! Test 7: obj_Add10, one node, local idof 2 of variable 2
BLOCK
  vec = 0.0_DFP
  CALL Add(vec=vec, obj=objNodes, nodenum=2, VALUE=3.0_DFP, &
           scale=1.0_DFP, ivar=2, idof=2)
  CALL OK(isEqual(vec, expect([6], [3.0_DFP])), "Add10: NODES_FMT")
  vec = 0.0_DFP
  CALL Add(vec=vec, obj=objDOF, nodenum=2, VALUE=3.0_DFP, &
           scale=1.0_DFP, ivar=2, idof=2)
  CALL OK(isEqual(vec, expect([8], [3.0_DFP])), "Add10: DOF_FMT")
END BLOCK

! Test 8: obj_Add11, one node, (ivar=2, spacecompo=2, timecompo=1)
BLOCK
  vec = 0.0_DFP
  CALL Add(vec=vec, obj=objNodes, nodenum=1, VALUE=5.0_DFP, &
           scale=1.0_DFP, ivar=2, spacecompo=2, timecompo=1)
  CALL OK(isEqual(vec, expect([3], [5.0_DFP])), "Add11: NODES_FMT")
  vec = 0.0_DFP
  CALL Add(vec=vec, obj=objDOF, nodenum=1, VALUE=5.0_DFP, &
           scale=1.0_DFP, ivar=2, spacecompo=2, timecompo=1)
  CALL OK(isEqual(vec, expect([7], [5.0_DFP])), "Add11: DOF_FMT")
END BLOCK

! Test 9: obj_Add3 with 1100 nodes, more than the internal buffer (1024)
BLOCK
  TYPE(DOF_) :: obj
  REAL(DFP), ALLOCATABLE :: bigvec(:)
  INTEGER(I4B) :: ii
  CALL Initiate(obj=obj, tNodes=[1100], names=["P"], spacecompo=[-1], &
                timecompo=[1], storagefmt=NODES_FMT)
  ALLOCATE (bigvec(1100))
  bigvec = 0.0_DFP
  CALL Add(vec=bigvec, obj=obj, nodenum=[(ii, ii=1, 1100)], &
           VALUE=[(REAL(ii, DFP), ii=1, 1100)], scale=1.0_DFP, idof=1)
  CALL OK(isEqual(bigvec, [(REAL(ii, DFP), ii=1, 1100)]), &
          "Add3: large nodenum")
  CALL DEALLOCATE(obj)
END BLOCK

CALL DEALLOCATE(objNodes)
CALL DEALLOCATE(objDOF)

CONTAINS

! Returns a zero vector of size 9 with vals at locations indx
PURE FUNCTION expect(indx, vals) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: indx(:)
  REAL(DFP), INTENT(IN) :: vals(:)
  REAL(DFP) :: ans(9)
  ans = 0.0_DFP
  ans(indx) = vals
END FUNCTION expect

PURE FUNCTION isEqual(a, b) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(:)
  REAL(DFP), INTENT(IN) :: b(:)
  LOGICAL :: ans
  ans = SIZE(a) .EQ. SIZE(b)
  IF (.NOT. ans) RETURN
  ans = MAXVAL(ABS(a - b)) .LT. 1.0E-10_DFP
END FUNCTION isEqual

END PROGRAM main
