!> author: Vikas Sharma, Ph. D.
! date: 2026-12-25
! summary: Testing Outerprod with reused objects
!
! Description:
!   `obj1` and `obj2` first hold larger rules, so `obj%points` is larger
!   than the data. The result must use the data only.

PROGRAM main
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE BaseType, ONLY: TypeElemNameOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE QuadraturePoint_Method, ONLY: Initiate
USE QuadraturePoint_Method, ONLY: Outerprod
USE QuadraturePoint_Method, ONLY: SIZE
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(QuadraturePoint_) :: obj1, obj2, ans
INTEGER(I4B) :: ii, jj, cnt
LOGICAL :: isok

CALL Initiate(obj=obj1, tXi=3_I4B, tpoints=8_I4B)
CALL Initiate(obj=obj2, tXi=3_I4B, tpoints=9_I4B)
obj1%points = 99.0_DFP
obj2%points = 99.0_DFP

CALL Initiate(obj=obj1, elemType=TypeElemNameOpt%line, &
              domainName="BIUNIT", nips=[2_I4B], &
              quadratureType=qp%GaussLegendre)
CALL Initiate(obj=obj2, elemType=TypeElemNameOpt%line, &
              domainName="BIUNIT", nips=[3_I4B], &
              quadratureType=qp%GaussLegendre)

ans = Outerprod(obj1, obj2)

! Test 1: sizes
CALL OK(ans%isInit .AND. ans%txi .EQ. 2, "txi")
CALL OK(SIZE(ans, 1_I4B) .EQ. 3 .AND. SIZE(ans, 2_I4B) .EQ. 6, "size")

! Test 2: values, the points of obj2 vary fastest
isok = .TRUE.
cnt = 0
DO ii = 1, 2
  DO jj = 1, 3
    cnt = cnt + 1
    isok = isok .AND. ALL(ABS(ans%points(1:3, cnt) - &
           [obj1%points(1, ii), obj2%points(1, jj), &
            obj1%points(2, ii) * obj2%points(2, jj)]) .LT. tol)
  END DO
END DO
CALL OK(isok, "values")

! Test 3: integral of x**2 * y**4 on the biunit square
CALL OK(ABS(SUM(ans%points(1, 1:6)**2 * ans%points(2, 1:6)**4 &
                * ans%points(3, 1:6)) - 4.0_DFP / 15.0_DFP) .LT. tol, &
        "integral")

END PROGRAM main
