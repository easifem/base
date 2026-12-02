!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: ForceVectorNormal_ on a facet with normal (0, 1)
!
! The facet is a linear line element on [0, 2] in 2D, built by hand
! with a 2-point Gauss rule and the unit normal n = (0, 1). Then
! int N_I = [1, 1], so for constant data F_I = (c . n) [1, 1].

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: Matrix => TypeFEVariableMatrix
USE BaseType, ONLY: Scalar => TypeFEVariableScalar
USE BaseType, ONLY: Vector => TypeFEVariableVector
USE FEVariable_Method, ONLY: QuadratureVariable
USE ForceVectorNormal_Method, ONLY: ForceVectorNormal_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(ElemShapeData_) :: elemsd
TYPE(FEVariable_) :: cscalar, cvec, kmat
REAL(DFP) :: vec(2), mat(2, 2)

CALL FacetElement(2.0_DFP, elemsd)
vec = [5.0_DFP, 7.0_DFP]
! k = [1 2; 3 4], k . [1, 1] = [3, 7]
mat = RESHAPE([1.0_DFP, 3.0_DFP, 2.0_DFP, 4.0_DFP], [2, 2])
cscalar = QuadratureVariable(3.0_DFP, Scalar, Constant)
cvec = QuadratureVariable(vec, Vector, Constant)
kmat = QuadratureVariable(mat, Matrix, Constant)

! Test 1: c is a real vector, c . n = 7
BLOCK
  REAL(DFP) :: ans(3)
  INTEGER(I4B) :: tsize

  ans = -1.0_DFP
  CALL ForceVectorNormal_(test=elemsd, c=vec, ans=ans, tsize=tsize)
  CALL OK(tsize .EQ. 2, "real c: tsize = nns")
  CALL OK(ALL(ABS(ans(1:2) - 7.0_DFP) .LT. tol), "real c: (c . n) int N")
  CALL OK(ABS(ans(3) + 1.0_DFP) .LT. tol, "real c: ans(3) is not changed")

  CALL ForceVectorNormal_(test=elemsd, c=vec, ans=ans, tsize=tsize, &
                          scale=2.0_DFP, addContribution=.TRUE.)
  CALL OK(ALL(ABS(ans(1:2) - 21.0_DFP) .LT. tol), &
          "real c: ans + 2 (c . n) int N")
END BLOCK

! Test 2: c is a vector FEVariable
BLOCK
  REAL(DFP) :: ans(2)
  INTEGER(I4B) :: tsize

  CALL ForceVectorNormal_(test=elemsd, c=cvec, crank=Vector, ans=ans, &
                          tsize=tsize)
  CALL OK(ALL(ABS(ans - 7.0_DFP) .LT. tol), "vector c: (c . n) int N")
END BLOCK

! Test 3: scalar c1 times real vector c2
BLOCK
  REAL(DFP) :: ans(2)
  INTEGER(I4B) :: tsize

  CALL ForceVectorNormal_(test=elemsd, c1=cscalar, c1rank=Scalar, &
                          c2=vec, ans=ans, tsize=tsize)
  CALL OK(ALL(ABS(ans - 21.0_DFP) .LT. tol), &
          "c1, real c2: c1 (c2 . n) int N")
END BLOCK

! Test 4: scalar c1 times vector FEVariable c2
BLOCK
  REAL(DFP) :: ans(2)
  INTEGER(I4B) :: tsize

  CALL ForceVectorNormal_(test=elemsd, c1=cscalar, c1rank=Scalar, &
                          c2=cvec, c2rank=Vector, ans=ans, tsize=tsize)
  CALL OK(ALL(ABS(ans - 21.0_DFP) .LT. tol), &
          "c1, vector c2: c1 (c2 . n) int N")
END BLOCK

! Test 5: matrix k times real vector c, (k c) . n = 7
BLOCK
  REAL(DFP) :: ans(2)
  INTEGER(I4B) :: tsize

  CALL ForceVectorNormal_(test=elemsd, c1=kmat, c1rank=Matrix, &
                          c2=[1.0_DFP, 1.0_DFP], ans=ans, tsize=tsize)
  CALL OK(ALL(ABS(ans - 7.0_DFP) .LT. tol), "k, real c: (k c . n) int N")
END BLOCK

! Test 6: matrix k times vector FEVariable c, (k c) . n = 43
BLOCK
  REAL(DFP) :: ans(2)
  INTEGER(I4B) :: tsize

  ! k . [5, 7] = [19, 43]
  CALL ForceVectorNormal_(test=elemsd, c1=kmat, c1rank=Matrix, c2=cvec, &
                          c2rank=Vector, ans=ans, tsize=tsize)
  CALL OK(ALL(ABS(ans - 43.0_DFP) .LT. tol), &
          "k, vector c: (k c . n) int N")
END BLOCK

CONTAINS

! Linear facet [0, elen] x {0} in 2D, 2-point Gauss rule, normal (0, 1)
SUBROUTINE FacetElement(elen, esd)
  REAL(DFP), INTENT(IN) :: elen
  TYPE(ElemShapeData_), INTENT(INOUT) :: esd
  REAL(DFP) :: xi(2)
  INTEGER(I4B) :: ips

  xi = [-1.0_DFP, 1.0_DFP] / SQRT(3.0_DFP)
  esd%nsd = 2
  esd%xidim = 1
  esd%nns = 2
  esd%nips = 2
  ALLOCATE (esd%N(2, 2), esd%ws(2), esd%js(2), esd%thickness(2), &
            esd%normal(3, 2))
  esd%ws = 1.0_DFP
  esd%js = elen / 2.0_DFP
  esd%thickness = 1.0_DFP
  esd%normal = 0.0_DFP
  esd%normal(2, :) = 1.0_DFP
  DO ips = 1, 2
    esd%N(1, ips) = 0.5_DFP * (1.0_DFP - xi(ips))
    esd%N(2, ips) = 0.5_DFP * (1.0_DFP + xi(ips))
  END DO
END SUBROUTINE FacetElement

END PROGRAM main
