!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Norm2Error(obj, dofobj, ivarobj, spaceCompoObj,
!   timeCompoObj, obj2, dofobj2, ivarobj2, spaceCompoobj2,
!   timeCompoobj2) for one space-time component
!
! Description:
!   One physical variable U with 2 nodes, 2 space components and
!   2 time components. Component (s, t) is the degree of freedom
!   s + 2 * (t - 1). The nodal values are
!   U(1,1) = [1, 2], U(2,1) = [3, 4], U(1,2) = [5, 6],
!   U(2,2) = [7, 8].
!   obj stores them in FMT_NODES, obj2 stores perturbed values in
!   FMT_DOF. The errors are 12, 5, 9 and 12.

PROGRAM main
USE BaseType, ONLY: DOF_
USE BaseType, ONLY: RealVector_
USE DOF_Method, ONLY: DEALLOCATE
USE DOF_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: FMT_DOF
USE GlobalData, ONLY: FMT_NODES
USE GlobalData, ONLY: I4B
USE RealVector_Method, ONLY: Norm2Error
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(DOF_) :: dofN, dofD
TYPE(RealVector_) :: obj, obj2

CALL Initiate(obj=dofN, tNodes=[2_I4B], names=["U"], &
              spacecompo=[2_I4B], timecompo=[2_I4B], &
              storagefmt=FMT_NODES)
CALL Initiate(obj=dofD, tNodes=[2_I4B], names=["U"], &
              spacecompo=[2_I4B], timecompo=[2_I4B], &
              storagefmt=FMT_DOF)

! node-wise: (U(1,1), U(2,1), U(1,2), U(2,2)) at node 1, then node 2
obj%val = [1.0_DFP, 3.0_DFP, 5.0_DFP, 7.0_DFP, &
           2.0_DFP, 4.0_DFP, 6.0_DFP, 8.0_DFP]
! dof-wise: U(1,1), U(2,1), U(1,2), U(2,2), perturbed by
! [12, 0], [3, 4], [0, 9] and [12, 0]
obj2%val = [13.0_DFP, 2.0_DFP, 6.0_DFP, 8.0_DFP, &
            5.0_DFP, 15.0_DFP, 19.0_DFP, 8.0_DFP]

! Test 1: space component 1, time component 1
BLOCK
  REAL(DFP) :: ans
  ans = Norm2Error(obj=obj, dofobj=dofN, ivarobj=1_I4B, &
                   spaceCompoObj=1_I4B, timeCompoObj=1_I4B, obj2=obj2, &
                   dofobj2=dofD, ivarobj2=1_I4B, spaceCompoobj2=1_I4B, &
                   timeCompoobj2=1_I4B)
  CALL OK(ABS(ans - 12.0_DFP) .LT. tol, "U(1,1): error is 12")
END BLOCK

! Test 2: space component 2, time component 1
BLOCK
  REAL(DFP) :: ans
  ans = Norm2Error(obj=obj, dofobj=dofN, ivarobj=1_I4B, &
                   spaceCompoObj=2_I4B, timeCompoObj=1_I4B, obj2=obj2, &
                   dofobj2=dofD, ivarobj2=1_I4B, spaceCompoobj2=2_I4B, &
                   timeCompoobj2=1_I4B)
  CALL OK(ABS(ans - 5.0_DFP) .LT. tol, "U(2,1): error is 5")
END BLOCK

! Test 3: space component 1, time component 2
BLOCK
  REAL(DFP) :: ans
  ans = Norm2Error(obj=obj, dofobj=dofN, ivarobj=1_I4B, &
                   spaceCompoObj=1_I4B, timeCompoObj=2_I4B, obj2=obj2, &
                   dofobj2=dofD, ivarobj2=1_I4B, spaceCompoobj2=1_I4B, &
                   timeCompoobj2=2_I4B)
  CALL OK(ABS(ans - 9.0_DFP) .LT. tol, "U(1,2): error is 9")
END BLOCK

! Test 4: space component 2, time component 2
BLOCK
  REAL(DFP) :: ans
  ans = Norm2Error(obj=obj, dofobj=dofN, ivarobj=1_I4B, &
                   spaceCompoObj=2_I4B, timeCompoObj=2_I4B, obj2=obj2, &
                   dofobj2=dofD, ivarobj2=1_I4B, spaceCompoobj2=2_I4B, &
                   timeCompoobj2=2_I4B)
  CALL OK(ABS(ans - 12.0_DFP) .LT. tol, "U(2,2): error is 12")
END BLOCK

CALL DEALLOCATE (dofN)
CALL DEALLOCATE (dofD)

END PROGRAM main
