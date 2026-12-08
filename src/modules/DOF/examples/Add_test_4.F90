!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Testing Add for several space or time components (obj_Add6,
! obj_Add7, obj_Add12, obj_Add13)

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

! One variable "U" on 3 nodes with 2 space and 2 time components.
! idof = spacecompo + (timecompo - 1) * 2, so tdof = 4 and the size of
! vec is 12.
! NODES_FMT: location of (node, idof) is (node - 1) * 4 + idof
! DOF_FMT:   location of (node, idof) is (idof - 1) * 3 + node
TYPE(DOF_) :: objNodes, objDOF
REAL(DFP) :: vec(12)

CALL Initiate(obj=objNodes, tNodes=[3], names=["U"], spacecompo=[2], &
              timecompo=[2], storagefmt=NODES_FMT)
CALL Initiate(obj=objDOF, tNodes=[3], names=["U"], spacecompo=[2], &
              timecompo=[2], storagefmt=DOF_FMT)

! Test 1: obj_Add6, spacecompo = 2 and timecompo = [1, 2], so idof is
! [2, 4]. value holds size(nodenum) * size(timecompo) entries, node by
! node: [u(1, 2), u(1, 4), u(3, 2), u(3, 4)]
BLOCK
  vec = 0.0_DFP
  CALL Add(vec=vec, obj=objNodes, nodenum=[1, 3], &
           VALUE=[1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP], scale=1.0_DFP, &
           ivar=1, spacecompo=2, timecompo=[1, 2])
  CALL OK(isEqual(vec, expect([2, 4, 10, 12], &
                              [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP])), &
          "Add6: NODES_FMT")
  vec = 0.0_DFP
  CALL Add(vec=vec, obj=objDOF, nodenum=[1, 3], &
           VALUE=[1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP], scale=1.0_DFP, &
           ivar=1, spacecompo=2, timecompo=[1, 2])
  CALL OK(isEqual(vec, expect([4, 10, 6, 12], &
                              [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP])), &
          "Add6: DOF_FMT")
END BLOCK

! Test 2: obj_Add6, one value for all nodes and components
BLOCK
  vec = 0.0_DFP
  CALL Add(vec=vec, obj=objNodes, nodenum=[1, 3], VALUE=[5.0_DFP], &
           scale=1.0_DFP, ivar=1, spacecompo=2, timecompo=[1, 2])
  CALL OK(isEqual(vec, expect([2, 4, 10, 12], &
                              [5.0_DFP, 5.0_DFP, 5.0_DFP, 5.0_DFP])), &
          "Add6: size(value) = 1")
END BLOCK

! Test 3: obj_Add7, spacecompo = [1, 2] and timecompo = 2, so idof is
! [3, 4]
BLOCK
  vec = 0.0_DFP
  CALL Add(vec=vec, obj=objNodes, nodenum=[2], &
           VALUE=[1.0_DFP, 2.0_DFP], scale=1.0_DFP, &
           ivar=1, spacecompo=[1, 2], timecompo=2)
  CALL OK(isEqual(vec, expect([7, 8], [1.0_DFP, 2.0_DFP])), &
          "Add7: NODES_FMT")
  vec = 0.0_DFP
  CALL Add(vec=vec, obj=objDOF, nodenum=[2], &
           VALUE=[1.0_DFP, 2.0_DFP], scale=1.0_DFP, &
           ivar=1, spacecompo=[1, 2], timecompo=2)
  CALL OK(isEqual(vec, expect([8, 11], [1.0_DFP, 2.0_DFP])), &
          "Add7: DOF_FMT")
END BLOCK

! Test 4: obj_Add12, one node, spacecompo = 1 and timecompo = [1, 2],
! so idof is [1, 3]; the same value goes to every location
BLOCK
  vec = 0.0_DFP
  CALL Add(vec=vec, obj=objNodes, nodenum=3, VALUE=2.0_DFP, &
           scale=3.0_DFP, ivar=1, spacecompo=1, timecompo=[1, 2])
  CALL OK(isEqual(vec, expect([9, 11], [6.0_DFP, 6.0_DFP])), &
          "Add12: NODES_FMT")
  vec = 0.0_DFP
  CALL Add(vec=vec, obj=objDOF, nodenum=3, VALUE=2.0_DFP, &
           scale=3.0_DFP, ivar=1, spacecompo=1, timecompo=[1, 2])
  CALL OK(isEqual(vec, expect([3, 9], [6.0_DFP, 6.0_DFP])), &
          "Add12: DOF_FMT")
END BLOCK

! Test 5: obj_Add13, one node, spacecompo = [1, 2] and timecompo = 2,
! so idof is [3, 4]
BLOCK
  vec = 0.0_DFP
  CALL Add(vec=vec, obj=objNodes, nodenum=1, VALUE=1.0_DFP, &
           scale=1.0_DFP, ivar=1, spacecompo=[1, 2], timecompo=2)
  CALL OK(isEqual(vec, expect([3, 4], [1.0_DFP, 1.0_DFP])), &
          "Add13: NODES_FMT")
  vec = 0.0_DFP
  CALL Add(vec=vec, obj=objDOF, nodenum=1, VALUE=1.0_DFP, &
           scale=1.0_DFP, ivar=1, spacecompo=[1, 2], timecompo=2)
  CALL OK(isEqual(vec, expect([7, 10], [1.0_DFP, 1.0_DFP])), &
          "Add13: DOF_FMT")
END BLOCK

CALL DEALLOCATE(objNodes)
CALL DEALLOCATE(objDOF)

CONTAINS

! Returns a zero vector of size 12 with vals at locations indx
PURE FUNCTION expect(indx, vals) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: indx(:)
  REAL(DFP), INTENT(IN) :: vals(:)
  REAL(DFP) :: ans(12)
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
