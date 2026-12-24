!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Testing GetTotalQuadraturePoints of prism, pyramid and point
!
! Description:
!   A point has no rule. A debug build of the library stops, a release
!   build returns 0. `DEBUG_VER` comes from the library, so it tells which
!   build the program links to.
!
!   The error stops the program. So the program runs itself with an
!   argument, and looks for the result in the output.

PROGRAM main
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE GlobalData, ONLY: Hexahedron8
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Point1
USE GlobalData, ONLY: Prism6
USE GlobalData, ONLY: Pyramid5
USE QuadraturePoint_Method, ONLY: GetTotalQuadraturePoints
USE Test_Method, ONLY: OK
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: expected = "No case found for given topo"
#else
CHARACTER(*), PARAMETER :: expected = "result: 0"
#endif

IF (COMMAND_ARGUMENT_COUNT() .GT. 0) THEN
  PRINT "(A,I0)", "result: ", GetCount(Point1)
  STOP
END IF

! Test 1: a supported element
CALL OK(GetCount(Hexahedron8) .EQ. 8_I4B, "hexahedron has 8 points")

! Test 2: 3 triangle points times 2 points in z
CALL OK(GetCount(Prism6) .EQ. 6_I4B, "prism has 6 points")

! Test 3: 2 points in each direction
CALL OK(GetCount(Pyramid5) .EQ. 8_I4B, "pyramid has 8 points")

! Test 4: a point has no rule
CALL RunChild()

CONTAINS

!> Runs this program for a point and looks for `expected`
SUBROUTINE RunChild()
  CHARACTER(1024) :: exe, message, output
  CHARACTER(*), PARAMETER :: fname = "GetTotalQuadraturePoints_test_2.txt"
  INTEGER :: status, cmdstatus, iunit, ios
  LOGICAL :: found, finished

  CALL GET_COMMAND_ARGUMENT(0, exe)
  status = -1
  CALL EXECUTE_COMMAND_LINE( &
    '"'//TRIM(exe)//'" point > '//fname//' 2>&1', &
    exitstat=status, cmdstat=cmdstatus, cmdmsg=message)
  CALL OK(cmdstatus .EQ. 0, "point: the program runs")

  found = .FALSE.
  finished = .FALSE.
  OPEN (NEWUNIT=iunit, FILE=fname, STATUS="OLD", ACTION="READ")
  readLoop: DO
    READ (iunit, "(A)", IOSTAT=ios, IOMSG=message) output
    IF (ios .NE. 0) EXIT readLoop
    IF (INDEX(output, expected) .GT. 0) found = .TRUE.
    IF (INDEX(output, "result:") .GT. 0) finished = .TRUE.
  END DO readLoop
  CLOSE (iunit, STATUS="DELETE")

  CALL OK(found, "point: "//expected)
  ! a debug build must stop before it prints the result
  CALL OK(finished .EQV. (INDEX(expected, "result:") .GT. 0), &
          "point: stops in a debug build only")
END SUBROUTINE RunChild

FUNCTION GetCount(elemType) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: elemType
  !! element type
  INTEGER(I4B) :: ans
  !! number of quadrature points of order 2 in each direction
  INTEGER(I4B), PARAMETER :: gl = qp%GaussLegendre

  ans = GetTotalQuadraturePoints(elemType=elemType, p=2_I4B, q=2_I4B, &
                                 r=2_I4B, quadratureType1=gl, &
                                 quadratureType2=gl, quadratureType3=gl)
END FUNCTION GetCount

END PROGRAM main
