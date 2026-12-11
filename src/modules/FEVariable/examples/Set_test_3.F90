!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Set grows obj%val when val has more values than the capacity

PROGRAM main
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: Matrix => TypeFEVariableMatrix
USE BaseType, ONLY: Scalar => TypeFEVariableScalar
USE BaseType, ONLY: Space => TypeFEVariableSpace
USE BaseType, ONLY: SpaceTime => TypeFEVariableSpaceTime
USE BaseType, ONLY: Time => TypeFEVariableTime
USE BaseType, ONLY: Vector => TypeFEVariableVector
USE FEVariable_Method, ONLY: ASSIGNMENT(=)
USE FEVariable_Method, ONLY: Deallocate
USE FEVariable_Method, ONLY: NodalVariable
USE FEVariable_Method, ONLY: Set
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: ii
REAL(DFP) :: v(24)
TYPE(FEVariable_) :: small
!! variable with two values. Copy keeps a larger allocation of its left
!! side, so obj is deallocated before each copy.

v = [(REAL(ii, DFP), ii=1, 24)]
small = NodalVariable(tsize=2, rank=Scalar, vartype=Space)

! Test 1: scalar overloads
BLOCK
  TYPE(FEVariable_) :: obj

  ! obj is not initiated here
  CALL Set(obj=obj, val=5.0_DFP, rank=Scalar, vartype=Constant, &
           scale=1.0_DFP, addContribution=.FALSE.)
  CALL OK(IsSet(obj, [1], [5.0_DFP]), "scalar constant")

  CALL Deallocate(obj)
  obj = small
  CALL Set(obj=obj, val=v(1:4), rank=Scalar, vartype=Space, &
           scale=1.0_DFP, addContribution=.FALSE.)
  CALL OK(IsSet(obj, [4], v(1:4)), "scalar space")

  CALL Deallocate(obj)
  obj = small
  CALL Set(obj=obj, val=v(1:4), rank=Scalar, vartype=Time, &
           scale=1.0_DFP, addContribution=.FALSE.)
  CALL OK(IsSet(obj, [4], v(1:4)), "scalar time")

  CALL Deallocate(obj)
  obj = small
  CALL Set(obj=obj, val=RESHAPE(v(1:6), [3, 2]), rank=Scalar, &
           vartype=SpaceTime, scale=1.0_DFP, addContribution=.FALSE.)
  CALL OK(IsSet(obj, [3, 2], v(1:6)), "scalar spaceTime")
END BLOCK

! Test 2: vector overloads
BLOCK
  TYPE(FEVariable_) :: obj

  small = NodalVariable(tsize=2, rank=Vector, vartype=Constant)

  CALL Deallocate(obj)
  obj = small
  CALL Set(obj=obj, val=v(1:3), rank=Vector, vartype=Constant, &
           scale=1.0_DFP, addContribution=.FALSE.)
  CALL OK(IsSet(obj, [3], v(1:3)), "vector constant")

  CALL Deallocate(obj)
  obj = small
  CALL Set(obj=obj, val=RESHAPE(v(1:6), [2, 3]), rank=Vector, &
           vartype=Space, scale=1.0_DFP, addContribution=.FALSE.)
  CALL OK(IsSet(obj, [2, 3], v(1:6)), "vector space")

  CALL Deallocate(obj)
  obj = small
  CALL Set(obj=obj, val=RESHAPE(v(1:6), [2, 3]), rank=Vector, &
           vartype=Time, scale=1.0_DFP, addContribution=.FALSE.)
  CALL OK(IsSet(obj, [2, 3], v(1:6)), "vector time")

  CALL Deallocate(obj)
  obj = small
  CALL Set(obj=obj, val=RESHAPE(v(1:12), [2, 3, 2]), rank=Vector, &
           vartype=SpaceTime, scale=1.0_DFP, addContribution=.FALSE.)
  CALL OK(IsSet(obj, [2, 3, 2], v(1:12)), "vector spaceTime")
END BLOCK

! Test 3: matrix overloads
BLOCK
  TYPE(FEVariable_) :: obj

  small = NodalVariable(nrow=1, ncol=2, rank=Matrix, vartype=Constant)

  CALL Deallocate(obj)
  obj = small
  CALL Set(obj=obj, val=RESHAPE(v(1:6), [2, 3]), rank=Matrix, &
           vartype=Constant, scale=1.0_DFP, addContribution=.FALSE.)
  CALL OK(IsSet(obj, [2, 3], v(1:6)), "matrix constant")

  CALL Deallocate(obj)
  obj = small
  CALL Set(obj=obj, val=RESHAPE(v(1:12), [2, 2, 3]), rank=Matrix, &
           vartype=Space, scale=1.0_DFP, addContribution=.FALSE.)
  CALL OK(IsSet(obj, [2, 2, 3], v(1:12)), "matrix space")

  CALL Deallocate(obj)
  obj = small
  CALL Set(obj=obj, val=RESHAPE(v(1:12), [2, 2, 3]), rank=Matrix, &
           vartype=Time, scale=1.0_DFP, addContribution=.FALSE.)
  CALL OK(IsSet(obj, [2, 2, 3], v(1:12)), "matrix time")

  CALL Deallocate(obj)
  obj = small
  CALL Set(obj=obj, val=RESHAPE(v(1:24), [2, 2, 3, 2]), rank=Matrix, &
           vartype=SpaceTime, scale=1.0_DFP, addContribution=.FALSE.)
  CALL OK(IsSet(obj, [2, 2, 3, 2], v(1:24)), "matrix spaceTime")
END BLOCK

! Test 4: addContribution keeps the old values, new entries start at zero
BLOCK
  TYPE(FEVariable_) :: obj

  obj = NodalVariable(tsize=2, rank=Scalar, vartype=Space)
  CALL Set(obj=obj, val=[10.0_DFP, 20.0_DFP], rank=Scalar, &
           vartype=Space, scale=1.0_DFP, addContribution=.FALSE.)
  CALL Set(obj=obj, val=v(1:4), rank=Scalar, vartype=Space, &
           scale=1.0_DFP, addContribution=.TRUE.)
  CALL OK(IsSet(obj, [4], [11.0_DFP, 22.0_DFP, 3.0_DFP, 4.0_DFP]), &
          "addContribution: old values are kept")
END BLOCK

! Test 5: obj is not initiated
BLOCK
  TYPE(FEVariable_) :: obj

  CALL Set(obj=obj, val=v(1:3), rank=Scalar, vartype=Space, &
           scale=1.0_DFP, addContribution=.FALSE.)
  CALL OK(IsSet(obj, [3], v(1:3)), "not initiated: values are set")

  CALL Set(obj=obj, val=v(1:2), rank=Scalar, vartype=Space, &
           scale=1.0_DFP, addContribution=.FALSE.)
  CALL OK(obj%capacity .GE. 3, "smaller val: capacity does not shrink")
END BLOCK

CONTAINS

!> True if obj has shape s, values ans and enough capacity for them
FUNCTION IsSet(obj, s, ans) RESULT(isok)
  TYPE(FEVariable_), INTENT(IN) :: obj
  !! finite element variable
  INTEGER(I4B), INTENT(IN) :: s(:)
  !! expected shape
  REAL(DFP), INTENT(IN) :: ans(:)
  !! expected values, SIZE(ans) = PRODUCT(s)
  LOGICAL(LGT) :: isok
  !! true if all match

  isok = ALLOCATED(obj%val)
  IF (.NOT. isok) RETURN

  isok = (obj%capacity .GE. SIZE(ans)) &
         .AND. (SIZE(obj%val) .EQ. obj%capacity)
  IF (.NOT. isok) RETURN

  isok = (obj%len .EQ. SIZE(ans)) .AND. ALL(obj%s(1:SIZE(s)) .EQ. s) &
         .AND. ALL(ABS(obj%val(1:SIZE(ans)) - ans) .LT. 1.0E-12_DFP)
END FUNCTION IsSet

END PROGRAM main
