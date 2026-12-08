!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing GetValue that copies space-time components between vectors
!
! obj and ans have one physical variable U with 2 space components and
! 2 time components on 3 nodes. So U has 4 degrees of freedom:
! idof = spaceCompo + (timeCompo - 1) * 2.
! obj uses DOF_FMT; entry (idof, node) holds 10*idof + node.
! ans uses NODES_FMT, so idof d of ans is stored in ans%val(d:12:4).

PROGRAM main
USE BaseType, ONLY: DOF_
USE BaseType, ONLY: RealVector_
USE DOF_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DOF_FMT
USE GlobalData, ONLY: NODES_FMT
USE RealVector_Method, ONLY: GetValue
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(DOF_) :: dofobj, dofvalue
TYPE(RealVector_) :: obj, ans

CALL Initiate(obj=dofobj, tNodes=[3], names=["U"], spacecompo=[2], &
              timecompo=[2], storagefmt=DOF_FMT)
CALL Initiate(obj=dofvalue, tNodes=[3], names=["U"], spacecompo=[2], &
              timecompo=[2], storagefmt=NODES_FMT)

obj%val = [11.0_DFP, 12.0_DFP, 13.0_DFP, &
           21.0_DFP, 22.0_DFP, 23.0_DFP, &
           31.0_DFP, 32.0_DFP, 33.0_DFP, &
           41.0_DFP, 42.0_DFP, 43.0_DFP]
ALLOCATE (ans%val(12))

! Test 1: one space and one time component, same component
BLOCK
  ans%val = 0.0_DFP
  CALL GetValue(obj=obj, dofobj=dofobj, ivarobj=1, spaceCompoObj=2, &
                timeCompoObj=1, VALUE=ans, dofvalue=dofvalue, &
                ivarvalue=1, spaceCompoValue=2, timeCompoValue=1)
  CALL OK(ALL(ABS(ans%val(2:12:4) - [21.0_DFP, 22.0_DFP, 23.0_DFP]) &
              .LT. tol), "GetValue: spaceCompo=2, timeCompo=1")
END BLOCK

! Test 2: one space and one time component, another component
BLOCK
  ans%val = 0.0_DFP
  CALL GetValue(obj=obj, dofobj=dofobj, ivarobj=1, spaceCompoObj=1, &
                timeCompoObj=2, VALUE=ans, dofvalue=dofvalue, &
                ivarvalue=1, spaceCompoValue=1, timeCompoValue=1)
  CALL OK(ALL(ABS(ans%val(1:12:4) - [31.0_DFP, 32.0_DFP, 33.0_DFP]) &
              .LT. tol), "GetValue: timeCompo 2 to timeCompo 1")
  CALL OK(ALL(ABS(ans%val(3:12:4)) .LT. tol), &
          "GetValue: timeCompo 2 to timeCompo 1, others unchanged")
END BLOCK

! Test 3: one space component and several time components
BLOCK
  ans%val = 0.0_DFP
  CALL GetValue(obj=obj, dofobj=dofobj, ivarobj=1, spaceCompoObj=1, &
                timeCompoObj=[1, 2], VALUE=ans, dofvalue=dofvalue, &
                ivarvalue=1, spaceCompoValue=1, timeCompoValue=[1, 2])
  CALL OK(ALL(ABS(ans%val(1:12:4) - [11.0_DFP, 12.0_DFP, 13.0_DFP]) &
              .LT. tol), "GetValue: timeCompo=[1,2], idof 1")
  CALL OK(ALL(ABS(ans%val(3:12:4) - [31.0_DFP, 32.0_DFP, 33.0_DFP]) &
              .LT. tol), "GetValue: timeCompo=[1,2], idof 3")
END BLOCK

! Test 4: several space components and one time component
BLOCK
  ans%val = 0.0_DFP
  CALL GetValue(obj=obj, dofobj=dofobj, ivarobj=1, spaceCompoObj=[1, 2], &
                timeCompoObj=2, VALUE=ans, dofvalue=dofvalue, &
                ivarvalue=1, spaceCompoValue=[1, 2], timeCompoValue=2)
  CALL OK(ALL(ABS(ans%val(3:12:4) - [31.0_DFP, 32.0_DFP, 33.0_DFP]) &
              .LT. tol), "GetValue: spaceCompo=[1,2], idof 3")
  CALL OK(ALL(ABS(ans%val(4:12:4) - [41.0_DFP, 42.0_DFP, 43.0_DFP]) &
              .LT. tol), "GetValue: spaceCompo=[1,2], idof 4")
END BLOCK

DEALLOCATE (obj%val, ans%val)

END PROGRAM main
