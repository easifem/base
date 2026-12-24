!> author: Vikas Sharma, Ph. D.
! date: 2026-12-25
! summary: Initiate with a number of points that has no rule
!
! Description:
!   obj_Initiate12 gets 7 points for a tetrahedron and 5 triangle points
!   for a prism. No rule has these numbers, so obj must be empty, also
!   when it had points before. A valid number must still work after that.

PROGRAM main
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE BaseType, ONLY: TypeElemNameOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE QuadraturePoint_Method, ONLY: Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(QuadraturePoint_) :: obj

CALL Check(TypeElemNameOpt%tetrahedron, 7_I4B, 4_I4B, 1.0_DFP / 6.0_DFP, &
           "tetrahedron")
CALL Check(TypeElemNameOpt%prism, 5_I4B, 3_I4B, 0.5_DFP, "prism")

CONTAINS

!> Checks one element with a valid, a wrong and again a valid number
SUBROUTINE Check(elemType, wrong, valid, volume, name)
  INTEGER(I4B), INTENT(IN) :: elemType
  !! element type
  INTEGER(I4B), INTENT(IN) :: wrong
  !! number of points without a rule
  INTEGER(I4B), INTENT(IN) :: valid
  !! number of points with a rule
  REAL(DFP), INTENT(IN) :: volume
  !! volume of the unit element
  CHARACTER(*), INTENT(IN) :: name
  !! name of the element

  CALL Get(elemType, valid)
  CALL OK(obj%isInit .AND. obj%txi .EQ. 3, name//": valid number")

  CALL Get(elemType, wrong)
  CALL OK(.NOT. obj%isInit .AND. .NOT. ALLOCATED(obj%points), &
          name//": wrong number, no points")
  CALL OK(obj%txi .EQ. 0 .AND. obj%nrow .EQ. 0 .AND. obj%ncol .EQ. 0, &
          name//": wrong number, sizes are zero")

  CALL Get(elemType, valid)
  CALL OK(ABS(SUM(obj%points(obj%nrow, 1:obj%ncol)) - volume) .LT. tol, &
          name//": valid number again, volume")
END SUBROUTINE Check

!> Initiates `obj` for `n` points, and one point in z
SUBROUTINE Get(elemType, n)
  INTEGER(I4B), INTENT(IN) :: elemType
  !! element type
  INTEGER(I4B), INTENT(IN) :: n
  !! number of points

  CALL Initiate(obj=obj, elemType=elemType, domainName="UNIT", &
                nipsx=[n], nipsy=[1_I4B], nipsz=[1_I4B], &
                quadratureType1=qp%GaussLegendre, &
                quadratureType2=qp%GaussLegendre, &
                quadratureType3=qp%GaussLegendre)
END SUBROUTINE Get

END PROGRAM main
