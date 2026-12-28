!> author: Vikas Sharma, Ph. D.
! date: 2026-12-28
! summary: Initiate and Deallocate of CellFEWorkData_
!
! Initiate allocates fecon, geofecon and xij and sets the counters to
! zero. Deallocate frees every array and resets the counters.

PROGRAM main
USE BaseType, ONLY: CellFEWorkData_
USE CellFEWorkData_Method, ONLY: CellFEWorkDataDeallocate => DEALLOCATE
USE CellFEWorkData_Method, ONLY: CellFEWorkDataDisplay => Display
USE CellFEWorkData_Method, ONLY: CellFEWorkDataInitiate => Initiate
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(CellFEWorkData_) :: obj

! Test 1: Initiate allocates the arrays
CALL CellFEWorkDataInitiate(obj=obj, maxFeCon=10_I4B, maxGeoFeCon=4_I4B)

CALL OK(SIZE(obj%fecon) .EQ. 10, "Initiate: size of fecon")
CALL OK(SIZE(obj%geofecon) .EQ. 4, "Initiate: size of geofecon")
CALL OK(ALL(SHAPE(obj%xij) .EQ. [3, 4]), "Initiate: shape of xij")
CALL OK((obj%fecon_tsize .EQ. 0) .AND. (obj%geofecon_tsize .EQ. 0) .AND. &
        (obj%xij_nrow .EQ. 0) .AND. (obj%xij_ncol .EQ. 0), &
        "Initiate: counters are zero")

! Test 2: Display shows the part in use
obj%globalCell = 5
obj%fecon_tsize = 3
obj%fecon(1:3) = [7, 8, 9]
CALL CellFEWorkDataDisplay(obj, "obj: ")

! Test 3: Deallocate frees the arrays
CALL CellFEWorkDataDeallocate(obj)

CALL OK(.NOT. ALLOCATED(obj%fecon), "Deallocate: fecon")
CALL OK(.NOT. ALLOCATED(obj%geofecon), "Deallocate: geofecon")
CALL OK(.NOT. ALLOCATED(obj%xij), "Deallocate: xij")
CALL OK((obj%globalCell .EQ. 0) .AND. (obj%fecon_tsize .EQ. 0), &
        "Deallocate: counters are zero")

END PROGRAM main
