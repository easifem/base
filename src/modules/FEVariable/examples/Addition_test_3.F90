!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Addition of operands with different space and time sizes

PROGRAM main
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: Matrix => TypeFEVariableMatrix
USE BaseType, ONLY: Scalar => TypeFEVariableScalar
USE BaseType, ONLY: Space => TypeFEVariableSpace
USE BaseType, ONLY: SpaceTime => TypeFEVariableSpaceTime
USE BaseType, ONLY: Vector => TypeFEVariableVector
USE FEVariable_Method, ONLY: NodalVariable
USE FEVariable_Method, ONLY: OPERATOR(+)
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: ii
REAL(DFP) :: v(24), w(24)
TYPE(FEVariable_) :: ss, sst, st2, vs, vst, vt2, ms, mst, mt2

! The space variables ss, vs, ms have 2 space nodes.
! The space-time variables sst, vst, mst have 3 space and 2 time nodes.
! The space-time variables st2, vt2, mt2 have 2 space and 3 time nodes.
! Hence, every result has 2 space nodes and 2 time nodes.

v = [(REAL(ii, DFP), ii=1, 24)]
w = 100.0_DFP * v

ss = NodalVariable(w(1:2), Scalar, Space)
sst = NodalVariable(RESHAPE(v(1:6), [3, 2]), Scalar, SpaceTime)
st2 = NodalVariable(RESHAPE(w(1:6), [2, 3]), Scalar, SpaceTime)

vs = NodalVariable(RESHAPE(w(1:4), [2, 2]), Vector, Space)
vst = NodalVariable(RESHAPE(v(1:12), [2, 3, 2]), Vector, SpaceTime)
vt2 = NodalVariable(RESHAPE(w(1:12), [2, 2, 3]), Vector, SpaceTime)

ms = NodalVariable(RESHAPE(w(1:8), [2, 2, 2]), Matrix, Space)
mst = NodalVariable(RESHAPE(v(1:24), [2, 2, 3, 2]), Matrix, SpaceTime)
mt2 = NodalVariable(RESHAPE(w(1:24), [2, 2, 2, 3]), Matrix, SpaceTime)

! Test 1: scalar and scalar
BLOCK
  TYPE(FEVariable_) :: ans

  ! sst(1:2, :) + st2(:, 1:2)
  ans = sst + st2
  CALL OK(ALL(ans%s(1:2) .EQ. [2, 2]), "scalar scalar: shape")
  CALL OK(ALL(ABS(ans%val(1:4) - [101.0_DFP, 202.0_DFP, 304.0_DFP, &
                                  405.0_DFP]) .LT. 1.0E-10_DFP), &
          "scalar scalar: values")
END BLOCK

CALL Check(ss, sst, "scalar space + scalar spaceTime")
CALL Check(sst, ss, "scalar spaceTime + scalar space")
CALL Check(st2, sst, "scalar spaceTime + scalar spaceTime")

! Test 2: scalar and vector
CALL Check(ss, vst, "scalar space + vector spaceTime")
CALL Check(sst, vs, "scalar spaceTime + vector space")
CALL Check(sst, vt2, "scalar spaceTime + vector spaceTime")
CALL Check(vs, sst, "vector space + scalar spaceTime")
CALL Check(vst, ss, "vector spaceTime + scalar space")
CALL Check(vst, st2, "vector spaceTime + scalar spaceTime")

! Test 3: vector and vector
CALL Check(vs, vst, "vector space + vector spaceTime")
CALL Check(vst, vs, "vector spaceTime + vector space")
CALL Check(vst, vt2, "vector spaceTime + vector spaceTime")

! Test 4: scalar and matrix
CALL Check(ss, mst, "scalar space + matrix spaceTime")
CALL Check(sst, ms, "scalar spaceTime + matrix space")
CALL Check(sst, mt2, "scalar spaceTime + matrix spaceTime")
CALL Check(ms, sst, "matrix space + scalar spaceTime")
CALL Check(mst, ss, "matrix spaceTime + scalar space")
CALL Check(mst, st2, "matrix spaceTime + scalar spaceTime")

! Test 5: matrix and matrix
CALL Check(ms, mst, "matrix space + matrix spaceTime")
CALL Check(mst, ms, "matrix spaceTime + matrix space")
CALL Check(mst, mt2, "matrix spaceTime + matrix spaceTime")

CONTAINS

!> Check obj1 + obj2 at 2 space nodes and 2 time nodes
SUBROUTINE Check(obj1, obj2, msg)
  TYPE(FEVariable_), INTENT(IN) :: obj1
  !! first operand
  TYPE(FEVariable_), INTENT(IN) :: obj2
  !! second operand
  CHARACTER(*), INTENT(IN) :: msg
  !! label of the test

  TYPE(FEVariable_) :: ans
  INTEGER(I4B) :: nc, ic, ip, it, cnt
  LOGICAL(LGT) :: isok

  ans = obj1 + obj2
  nc = MAX(NumComp(obj1), NumComp(obj2))
  isok = ans%len .EQ. nc * 4

  cnt = 0
  IF (isok) THEN
    DO it = 1, 2
      DO ip = 1, 2
        DO ic = 1, nc
          cnt = cnt + 1
          isok = isok .AND. ABS(ans%val(cnt) - At(obj1, ic, ip, it) &
                                - At(obj2, ic, ip, it)) .LT. 1.0E-10_DFP
        END DO
      END DO
    END DO
  END IF

  CALL OK(isok, msg)
END SUBROUTINE Check

!> Number of components of obj
FUNCTION NumComp(obj) RESULT(ans)
  TYPE(FEVariable_), INTENT(IN) :: obj
  !! finite element variable
  INTEGER(I4B) :: ans
  !! 1 for a scalar, s(1) for a vector, s(1) * s(2) for a matrix

  ans = 1
  IF (obj%rank .EQ. fevaropt%vector) ans = obj%s(1)
  IF (obj%rank .EQ. fevaropt%matrix) ans = obj%s(1) * obj%s(2)
END FUNCTION NumComp

!> Value of component ic at space node ip and time node it
FUNCTION At(obj, ic, ip, it) RESULT(ans)
  TYPE(FEVariable_), INTENT(IN) :: obj
  !! space or space-time variable
  INTEGER(I4B), INTENT(IN) :: ic
  !! component, ignored for a scalar
  INTEGER(I4B), INTENT(IN) :: ip
  !! space node
  INTEGER(I4B), INTENT(IN) :: it
  !! time node, ignored for a space variable
  REAL(DFP) :: ans
  !! value

  INTEGER(I4B) :: nc, np, indx

  nc = NumComp(obj)
  indx = MIN(ic, nc) + (ip - 1) * nc

  IF (obj%varType .EQ. fevaropt%spacetime) THEN
    ! the last two entries of the shape are the space and time nodes
    np = obj%s(obj%tshape - 1)
    indx = indx + (it - 1) * nc * np
  END IF

  ans = obj%val(indx)
END FUNCTION At

END PROGRAM main
