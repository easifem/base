!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing GetValue that copies degrees of freedom between vectors
!
! obj and ans have a scalar P (idof 1) and a 2D vector U (idof 2, 3)
! on 3 nodes. obj uses DOF_FMT, ans uses NODES_FMT.
! Entry (idof, node) of obj holds 10*idof + node.
! In NODES_FMT, idof d of ans is stored in ans%val(d:9:3).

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

CALL Initiate(obj=dofobj, tNodes=[3, 3], names=["P", "U"], &
              spacecompo=[-1, 2], timecompo=[1, 1], storagefmt=DOF_FMT)
CALL Initiate(obj=dofvalue, tNodes=[3, 3], names=["P", "U"], &
              spacecompo=[-1, 2], timecompo=[1, 1], storagefmt=NODES_FMT)

obj%val = [11.0_DFP, 12.0_DFP, 13.0_DFP, &
           21.0_DFP, 22.0_DFP, 23.0_DFP, &
           31.0_DFP, 32.0_DFP, 33.0_DFP]
ALLOCATE (ans%val(9))

! Test 1: one global idof to the same idof
BLOCK
  ans%val = 0.0_DFP
  CALL GetValue(obj=obj, dofobj=dofobj, idofobj=2, VALUE=ans, &
                dofvalue=dofvalue, idofvalue=2)
  CALL OK(ALL(ABS(ans%val(2:9:3) - [21.0_DFP, 22.0_DFP, 23.0_DFP]) &
              .LT. tol), "GetValue: idofobj=2 to idofvalue=2")
  CALL OK(ALL(ABS(ans%val(1:9:3)) .LT. tol), &
          "GetValue: idofobj=2, other idof unchanged")
END BLOCK

! Test 2: one global idof to another idof
BLOCK
  ans%val = 0.0_DFP
  CALL GetValue(obj=obj, dofobj=dofobj, idofobj=2, VALUE=ans, &
                dofvalue=dofvalue, idofvalue=3)
  CALL OK(ALL(ABS(ans%val(3:9:3) - [21.0_DFP, 22.0_DFP, 23.0_DFP]) &
              .LT. tol), "GetValue: idofobj=2 to idofvalue=3")
END BLOCK

! Test 3: several global idof
BLOCK
  ans%val = 0.0_DFP
  CALL GetValue(obj=obj, dofobj=dofobj, idofobj=[2, 3], VALUE=ans, &
                dofvalue=dofvalue, idofvalue=[2, 3])
  CALL OK(ALL(ABS(ans%val(2:9:3) - [21.0_DFP, 22.0_DFP, 23.0_DFP]) &
              .LT. tol), "GetValue: idofobj=[2,3], idof 2")
  CALL OK(ALL(ABS(ans%val(3:9:3) - [31.0_DFP, 32.0_DFP, 33.0_DFP]) &
              .LT. tol), "GetValue: idofobj=[2,3], idof 3")
END BLOCK

! Test 4: physical variable and one local idof
BLOCK
  ans%val = 0.0_DFP
  CALL GetValue(obj=obj, dofobj=dofobj, ivarobj=2, idofobj=2, &
                VALUE=ans, dofvalue=dofvalue, ivarvalue=2, idofvalue=2)
  CALL OK(ALL(ABS(ans%val(3:9:3) - [31.0_DFP, 32.0_DFP, 33.0_DFP]) &
              .LT. tol), "GetValue: ivar=2, idof=2")
END BLOCK

! Test 5: physical variable and several local idof
BLOCK
  ans%val = 0.0_DFP
  CALL GetValue(obj=obj, dofobj=dofobj, ivarobj=2, idofobj=[1, 2], &
                VALUE=ans, dofvalue=dofvalue, ivarvalue=2, &
                idofvalue=[1, 2])
  CALL OK(ALL(ABS(ans%val(2:9:3) - [21.0_DFP, 22.0_DFP, 23.0_DFP]) &
              .LT. tol), "GetValue: ivar=2, idof=[1,2], idof 1")
  CALL OK(ALL(ABS(ans%val(3:9:3) - [31.0_DFP, 32.0_DFP, 33.0_DFP]) &
              .LT. tol), "GetValue: ivar=2, idof=[1,2], idof 2")
  CALL OK(ALL(ABS(ans%val(1:9:3)) .LT. tol), &
          "GetValue: ivar=2, idof=[1,2], P unchanged")
END BLOCK

DEALLOCATE (obj%val, ans%val)

END PROGRAM main
