!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Testing GetValue extracts a range or one dof of a RealVector_
!
! GetValue(obj, VALUE, istart, iend, stride) copies
! obj%val(istart:iend:stride) into VALUE%val(1:n). It allocates
! VALUE%val when it is not allocated or too small.
! The DOF_ forms copy the nodal values of one degree of freedom.

PROGRAM main
USE BaseType, ONLY: DOF_
USE BaseType, ONLY: RealVector_
USE DOF_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DOF_FMT
USE RealVector_Method, ONLY: GetValue
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(DOF_) :: dofobj
TYPE(RealVector_) :: obj

obj%val = [11.0_DFP, 12.0_DFP, 13.0_DFP, &
           21.0_DFP, 22.0_DFP, 23.0_DFP, &
           31.0_DFP, 32.0_DFP, 33.0_DFP]

CALL Initiate(obj=dofobj, tNodes=[3, 3], names=["P", "U"], &
              spacecompo=[-1, 2], timecompo=[1, 1], storagefmt=DOF_FMT)

! Test 1: VALUE not allocated, it gets the size of the range
BLOCK
  TYPE(RealVector_) :: ans
  CALL GetValue(obj=obj, VALUE=ans, istart=2, iend=8, stride=3)
  CALL OK(SIZE(ans%val) .EQ. 3, "GetValue: allocates VALUE")
  CALL OK(ALL(ABS(ans%val - [12.0_DFP, 22.0_DFP, 32.0_DFP]) .LT. tol), &
          "GetValue: range into unallocated VALUE")
END BLOCK

! Test 2: negative stride reads the range backwards
BLOCK
  TYPE(RealVector_) :: ans
  CALL GetValue(obj=obj, VALUE=ans, istart=9, iend=1, stride=-4)
  CALL OK(ALL(ABS(ans%val - [33.0_DFP, 22.0_DFP, 11.0_DFP]) .LT. tol), &
          "GetValue: negative stride")
END BLOCK

! Test 3: VALUE has exactly the size of one dof
BLOCK
  TYPE(RealVector_) :: ans
  ALLOCATE (ans%val(3))
  ans%val = 0.0_DFP
  CALL GetValue(obj=obj, dofobj=dofobj, VALUE=ans, idof=3)
  CALL OK(SIZE(ans%val) .EQ. 3, "GetValue: idof keeps size")
  CALL OK(ALL(ABS(ans%val - [31.0_DFP, 32.0_DFP, 33.0_DFP]) .LT. tol), &
          "GetValue: idof=3 into a VALUE of size 3")
END BLOCK

! Test 4: a larger VALUE keeps its size and its tail
BLOCK
  TYPE(RealVector_) :: ans
  ALLOCATE (ans%val(5))
  ans%val = -1.0_DFP
  CALL GetValue(obj=obj, dofobj=dofobj, VALUE=ans, ivar=1, idof=1)
  CALL OK(SIZE(ans%val) .EQ. 5, "GetValue: larger VALUE keeps size")
  CALL OK(ALL(ABS(ans%val - [11.0_DFP, 12.0_DFP, 13.0_DFP, -1.0_DFP, &
                             -1.0_DFP]) .LT. tol), &
          "GetValue: ivar=1, idof=1, tail unchanged")
END BLOCK

DEALLOCATE (obj%val)
END PROGRAM main
