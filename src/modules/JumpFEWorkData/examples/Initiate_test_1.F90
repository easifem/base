!> author: Vikas Sharma, Ph. D.
! date: 2026-12-28
! summary: Initiate and Deallocate of JumpFEWorkData_
!
! Initiate allocates the arrays of master and slave and fecon of the face.
! Deallocate frees every array and resets the components.

PROGRAM main
USE BaseType, ONLY: JumpFEWorkData_
USE GlobalData, ONLY: I4B
USE JumpFEWorkData_Method, ONLY: JumpFEWorkDataDeallocate => DEALLOCATE
USE JumpFEWorkData_Method, ONLY: JumpFEWorkDataDisplay => Display
USE JumpFEWorkData_Method, ONLY: JumpFEWorkDataInitiate => Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(JumpFEWorkData_) :: obj

! Test 1: Initiate with the default slave point method
CALL JumpFEWorkDataInitiate(obj=obj, maxFeCon=10_I4B, maxGeoFeCon=4_I4B)

CALL OK(SIZE(obj%fecon) .EQ. 20, "Initiate: size of fecon is 2 * maxFeCon")
CALL OK((SIZE(obj%master%fecon) .EQ. 10) .AND. &
        (SIZE(obj%slave%fecon) .EQ. 10), "Initiate: fecon of both cells")
CALL OK(ALL(SHAPE(obj%slave%xij) .EQ. [3, 4]), &
        "Initiate: shape of xij of slave")
CALL OK(obj%slavePointMethod .EQ. 2, "Initiate: default slavePointMethod")

! Test 2: Initiate with the inverse geometry map
CALL JumpFEWorkDataInitiate(obj=obj, maxFeCon=10_I4B, maxGeoFeCon=4_I4B, &
                            slavePointMethod=1_I4B)
CALL OK(obj%slavePointMethod .EQ. 1, "Initiate: slavePointMethod is 1")

! Test 3: Display shows the face and both cells
obj%facetElement = 7
obj%fecon_tsize = 2
obj%fecon(1:2) = [3, 5]
CALL JumpFEWorkDataDisplay(obj, "obj: ")

! Test 4: Deallocate frees the arrays
CALL JumpFEWorkDataDeallocate(obj)

CALL OK(.NOT. ALLOCATED(obj%fecon), "Deallocate: fecon")
CALL OK((.NOT. ALLOCATED(obj%master%fecon)) .AND. &
        (.NOT. ALLOCATED(obj%slave%fecon)), "Deallocate: both cells")
CALL OK((obj%facetElement .EQ. 0) .AND. (obj%fecon_tsize .EQ. 0) .AND. &
        (obj%slavePointMethod .EQ. 2), "Deallocate: components reset")

END PROGRAM main
