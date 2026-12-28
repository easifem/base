!> author: Vikas Sharma, Ph. D.
! date: 2026-12-28
! summary: Initiate and Deallocate of FaceFEWorkData_
!
! Initiate allocates the arrays of the parent CellFEWorkData_ and sets the
! face components to zero. Deallocate frees every array and resets the
! components.

PROGRAM main
USE BaseType, ONLY: FaceFEWorkData_
USE FaceFEWorkData_Method, ONLY: FaceFEWorkDataDeallocate => DEALLOCATE
USE FaceFEWorkData_Method, ONLY: FaceFEWorkDataDisplay => Display
USE FaceFEWorkData_Method, ONLY: FaceFEWorkDataInitiate => Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(FaceFEWorkData_) :: obj

! Test 1: Initiate allocates the arrays of the parent
obj%localFace = 2
obj%faceMeasure = 1.0_DFP
CALL FaceFEWorkDataInitiate(obj=obj, maxFeCon=10_I4B, maxGeoFeCon=4_I4B)

CALL OK(SIZE(obj%fecon) .EQ. 10, "Initiate: size of fecon")
CALL OK(SIZE(obj%geofecon) .EQ. 4, "Initiate: size of geofecon")
CALL OK(ALL(SHAPE(obj%xij) .EQ. [3, 4]), "Initiate: shape of xij")
CALL OK((obj%localFace .EQ. 0) .AND. (obj%faceOrient_tsize .EQ. 0) .AND. &
        (obj%faceMeasure .EQ. 0.0_DFP), "Initiate: face data is zero")

! Test 2: Display shows the parent part and the face part
obj%localFace = 3
obj%faceOrient_tsize = 1
obj%faceOrient(1) = -1
CALL FaceFEWorkDataDisplay(obj, "obj: ")

! Test 3: Deallocate frees the arrays
CALL FaceFEWorkDataDeallocate(obj)

CALL OK(.NOT. ALLOCATED(obj%fecon), "Deallocate: fecon")
CALL OK(.NOT. ALLOCATED(obj%xij), "Deallocate: xij")
CALL OK((obj%localFace .EQ. 0) .AND. (obj%faceOrient_tsize .EQ. 0) .AND. &
        ALL(obj%faceOrient .EQ. 0), "Deallocate: face data is zero")

END PROGRAM main
