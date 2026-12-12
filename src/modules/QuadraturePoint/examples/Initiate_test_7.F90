!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Initiate with an unknown quadrature name gives an empty object
!
! Description:
!   obj_Initiate3 (order) and obj_Initiate4 (nips) get the name
!   "NoSuchQuadrature". They print an error and leave obj empty
!   (easifem/base#361).

PROGRAM main
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: ReferenceQuadrangle_
USE GlobalData, ONLY: I4B
USE QuadraturePoint_Method, ONLY: Initiate
USE ReferenceQuadrangle_Method, ONLY: ReferenceQuadrangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(QuadraturePoint_) :: obj
TYPE(ReferenceQuadrangle_) :: refElem

refElem = ReferenceQuadrangle(nsd=2_I4B, domainName="BIUNIT")

CALL Initiate(obj=obj, refElem=refElem, order=2_I4B, &
              quadratureType="GaussLegendre")
CALL OK(ALLOCATED(obj%points), "known name: points allocated")

CALL Initiate(obj=obj, refElem=refElem, order=2_I4B, &
              quadratureType="NoSuchQuadrature")
CALL OK(.NOT. ALLOCATED(obj%points) .AND. obj%txi .EQ. 0, &
        "unknown name, order: obj is empty")

CALL Initiate(obj=obj, refElem=refElem, nips=[3_I4B], &
              quadratureType="NoSuchQuadrature")
CALL OK(.NOT. ALLOCATED(obj%points) .AND. obj%txi .EQ. 0, &
        "unknown name, nips: obj is empty")

END PROGRAM main
