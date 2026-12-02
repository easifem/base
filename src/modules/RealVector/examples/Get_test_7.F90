!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing Get with a DOF_ object

PROGRAM main
USE BaseType, ONLY: DOF_
USE BaseType, ONLY: RealVector_
USE DOF_Method, ONLY: DEALLOCATE
USE DOF_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: FMT_DOF
USE GlobalData, ONLY: FMT_NODES
USE RealVector_Method, ONLY: ASSIGNMENT(=)
USE RealVector_Method, ONLY: Get
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(RealVector_) :: obj
TYPE(DOF_) :: dofobj
REAL(DFP), ALLOCATABLE :: ans(:)
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! One vector variable U with 2 components on 3 nodes.
! The value at node i, component j is 10*i + j.
! FMT_NODES stores node by node: [u1x, u1y, u2x, u2y, u3x, u3y]
CALL Initiate(obj=dofobj, tNodes=[3], names=["U"], spacecompo=[2], &
              timecompo=[1], storagefmt=FMT_NODES)
obj = [11.0_DFP, 12.0_DFP, 21.0_DFP, 22.0_DFP, 31.0_DFP, 32.0_DFP]

! Test 1: one node, one dof
BLOCK
  REAL(DFP) :: aval
  aval = Get(obj=obj, dofobj=dofobj, nodenum=2, ivar=1, idof=2)
  CALL OK(ABS(aval - 22.0_DFP) .LT. tol, &
          "Get: FMT_NODES, one node, one dof")
END BLOCK

! Test 2: several nodes, one dof
ans = Get(obj=obj, dofobj=dofobj, nodenum=[1, 3], ivar=1, idof=1)
CALL OK(ALL(ABS(ans - [11.0_DFP, 31.0_DFP]) .LT. tol), &
        "Get: FMT_NODES, several nodes, one dof")

! Test 3: several nodes, all dofs of ivar, node by node
ans = Get(obj=obj, dofobj=dofobj, nodenum=[1, 3], ivar=1)
CALL OK(ALL(ABS(ans - [11.0_DFP, 12.0_DFP, 31.0_DFP, 32.0_DFP]) &
            .LT. tol), "Get: FMT_NODES, several nodes, all dofs")

! Test 4: several nodes, one space and time component
ans = Get(obj=obj, dofobj=dofobj, nodenum=[2, 3], ivar=1, &
          spacecompo=2, timecompo=1)
CALL OK(ALL(ABS(ans - [22.0_DFP, 32.0_DFP]) .LT. tol), &
        "Get: FMT_NODES, spacecompo and timecompo")

! Test 5: all nodes of one dof
ans = Get(obj=obj, dofobj=dofobj, idof=2)
CALL OK(ALL(ABS(ans - [12.0_DFP, 22.0_DFP, 32.0_DFP]) .LT. tol), &
        "Get: FMT_NODES, all nodes of one dof")

CALL DEALLOCATE (dofobj)

! FMT_DOF stores dof by dof: [u1x, u2x, u3x, u1y, u2y, u3y]
CALL Initiate(obj=dofobj, tNodes=[3], names=["U"], spacecompo=[2], &
              timecompo=[1], storagefmt=FMT_DOF)
obj = [11.0_DFP, 21.0_DFP, 31.0_DFP, 12.0_DFP, 22.0_DFP, 32.0_DFP]

! Test 6: one node, one dof
BLOCK
  REAL(DFP) :: aval
  aval = Get(obj=obj, dofobj=dofobj, nodenum=2, ivar=1, idof=2)
  CALL OK(ABS(aval - 22.0_DFP) .LT. tol, &
          "Get: FMT_DOF, one node, one dof")
END BLOCK

! Test 7: several nodes, all dofs of ivar, dof by dof
ans = Get(obj=obj, dofobj=dofobj, nodenum=[1, 3], ivar=1)
CALL OK(ALL(ABS(ans - [11.0_DFP, 31.0_DFP, 12.0_DFP, 32.0_DFP]) &
            .LT. tol), "Get: FMT_DOF, several nodes, all dofs")

! Test 8: all nodes of one dof
ans = Get(obj=obj, dofobj=dofobj, idof=2)
CALL OK(ALL(ABS(ans - [12.0_DFP, 22.0_DFP, 32.0_DFP]) .LT. tol), &
        "Get: FMT_DOF, all nodes of one dof")

CALL DEALLOCATE (dofobj)
END PROGRAM main
