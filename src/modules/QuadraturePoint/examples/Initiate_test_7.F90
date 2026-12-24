!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Initiate with an unknown quadrature name
!
! Description:
!   obj_Initiate3 (order) and obj_Initiate4 (nips) get the name
!   "NoSuchQuadrature". A debug build of the library stops, a release
!   build leaves obj empty (easifem/base#361). `DEBUG_VER` comes from the
!   library, so it tells which build the program links to.
!
!   The error stops the program. So the program runs itself with the
!   name of the routine as the argument, and looks for the result in
!   the output.

PROGRAM main
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: ReferenceQuadrangle_
USE GlobalData, ONLY: I4B
USE QuadraturePoint_Method, ONLY: Initiate
USE ReferenceQuadrangle_Method, ONLY: ReferenceQuadrangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: expected = &
                           "stopped due to unknown quadratureType"
#else
CHARACTER(*), PARAMETER :: expected = "result: obj is empty"
#endif
TYPE(QuadraturePoint_) :: obj
TYPE(ReferenceQuadrangle_) :: refElem
CHARACTER(16) :: arg

refElem = ReferenceQuadrangle(nsd=2_I4B, domainName="BIUNIT")

CALL Initiate(obj=obj, refElem=refElem, order=2_I4B, &
              quadratureType="GaussLegendre")

IF (COMMAND_ARGUMENT_COUNT() .EQ. 0) THEN
  CALL OK(ALLOCATED(obj%points), "known name: points allocated")
  CALL RunChild("order")
  CALL RunChild("nips")

ELSE
  CALL GET_COMMAND_ARGUMENT(1, arg)

  IF (arg .EQ. "order") THEN
    CALL Initiate(obj=obj, refElem=refElem, order=2_I4B, &
                  quadratureType="NoSuchQuadrature")
  ELSE
    CALL Initiate(obj=obj, refElem=refElem, nips=[3_I4B], &
                  quadratureType="NoSuchQuadrature")
  END IF

  IF (.NOT. ALLOCATED(obj%points) .AND. obj%txi .EQ. 0) THEN
    PRINT "(A)", "result: obj is empty"
  END IF
END IF

CONTAINS

!> Runs this program for one routine and looks for `expected`
SUBROUTINE RunChild(name)
  CHARACTER(*), INTENT(IN) :: name
  !! `order` for obj_Initiate3, `nips` for obj_Initiate4
  CHARACTER(1024) :: exe, message
  INTEGER :: status, cmdstatus

  CALL GET_COMMAND_ARGUMENT(0, exe)

  ! grep returns 0 if it finds the text, else 1
  status = -1
  CALL EXECUTE_COMMAND_LINE( &
    '"'//TRIM(exe)//'" '//name//' 2>&1 | grep -q "'//expected//'"', &
    exitstat=status, cmdstat=cmdstatus, cmdmsg=message)

  CALL OK(cmdstatus .EQ. 0 .AND. status .EQ. 0, &
          "unknown name, "//name//": "//expected)
END SUBROUTINE RunChild

END PROGRAM main
