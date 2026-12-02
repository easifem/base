!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing GetPointer for the whole vector and for one dof

PROGRAM main
USE BaseType, ONLY: DOF_
USE BaseType, ONLY: RealVector_
USE DOF_Method, ONLY: DEALLOCATE
USE DOF_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: FMT_DOF
USE GlobalData, ONLY: FMT_NODES
USE RealVector_Method, ONLY: ASSIGNMENT(=)
USE RealVector_Method, ONLY: GetPointer
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(RealVector_), TARGET :: obj
TYPE(DOF_) :: dofobj
REAL(DFP), POINTER :: p(:)
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: pointer to the whole vector
obj = [1.0_DFP, 2.0_DFP, 3.0_DFP]
p => GetPointer(obj)
CALL OK(SIZE(p) .EQ. 3, "GetPointer: size of whole vector")
CALL OK(ALL(ABS(p - [1.0_DFP, 2.0_DFP, 3.0_DFP]) .LT. tol), &
        "GetPointer: values of whole vector")

! Test 2: writing through the pointer changes obj
p(2) = 20.0_DFP
CALL OK(ABS(obj%val(2) - 20.0_DFP) .LT. tol, &
        "GetPointer: pointer is associated with obj%val")
NULLIFY (p)

! Test 3: one vector variable with 2 components on 3 nodes,
! stored node by node: [u1x, u1y, u2x, u2y, u3x, u3y]
CALL Initiate(obj=dofobj, tNodes=[3], names=["U"], spacecompo=[2], &
              timecompo=[1], storagefmt=FMT_NODES)
obj = [11.0_DFP, 12.0_DFP, 21.0_DFP, 22.0_DFP, 31.0_DFP, 32.0_DFP]

p => GetPointer(obj=obj, dofobj=dofobj, idof=1)
CALL OK(SIZE(p) .EQ. 3, "GetPointer: FMT_NODES, size for idof=1")
CALL OK(ALL(ABS(p - [11.0_DFP, 21.0_DFP, 31.0_DFP]) .LT. tol), &
        "GetPointer: FMT_NODES, values for idof=1")

p => GetPointer(obj=obj, dofobj=dofobj, idof=2)
CALL OK(ALL(ABS(p - [12.0_DFP, 22.0_DFP, 32.0_DFP]) .LT. tol), &
        "GetPointer: FMT_NODES, values for idof=2")
NULLIFY (p)
CALL DEALLOCATE (dofobj)

! Test 4: same data stored dof by dof:
! [u1x, u2x, u3x, u1y, u2y, u3y]
CALL Initiate(obj=dofobj, tNodes=[3], names=["U"], spacecompo=[2], &
              timecompo=[1], storagefmt=FMT_DOF)
obj = [11.0_DFP, 21.0_DFP, 31.0_DFP, 12.0_DFP, 22.0_DFP, 32.0_DFP]

p => GetPointer(obj=obj, dofobj=dofobj, idof=2)
CALL OK(SIZE(p) .EQ. 3, "GetPointer: FMT_DOF, size for idof=2")
CALL OK(ALL(ABS(p - [12.0_DFP, 22.0_DFP, 32.0_DFP]) .LT. tol), &
        "GetPointer: FMT_DOF, values for idof=2")
NULLIFY (p)

CALL DEALLOCATE (dofobj)
END PROGRAM main
