!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Display a KeyValue_ and an array of KeyValue_

PROGRAM main
USE BaseType, ONLY: KeyValue_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE KeyValue_Method, ONLY: Display
USE KeyValue_Method, ONLY: KeyValue
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(KeyValue_) :: dict(2)
INTEGER(I4B) :: unitNo

dict(1) = KeyValue("n", 3_I4B)
dict(2) = KeyValue("E", 1.5_DFP)

OPEN (NEWUNIT=unitNo, STATUS="SCRATCH", ACTION="READWRITE")

! Test 1: an integer is labelled and shown as an integer
REWIND (unitNo)
CALL Display(dict(1), "", UnitNo=unitNo)
CALL OK(CountLines("IntRank0") .EQ. 1, "integer: label")
CALL OK(CountLines(".") .EQ. 0, "integer: no decimal point")

! Test 2: a real number is labelled and shown as a real number
REWIND (unitNo)
CALL Display(dict(2), "", UnitNo=unitNo)
CALL OK(CountLines("RealRank0") .EQ. 1, "real: label")
CALL OK(CountLines(".") .GE. 1, "real: decimal point")

! Test 3: an array shows the message once
REWIND (unitNo)
CALL Display(dict, "my dict", UnitNo=unitNo)
CALL OK(CountLines("my dict") .EQ. 1, "array: message once")
CALL OK(CountLines("IntRank0") .EQ. 1, "array: first entry")
CALL OK(CountLines("RealRank0") .EQ. 1, "array: second entry")

! Test 4: an unknown DataType has its own label
REWIND (unitNo)
dict(1)%DataType = -1
CALL Display(dict(1), "", UnitNo=unitNo)
CALL OK(CountLines("Unknown") .EQ. 1, "unknown DataType: label")

CLOSE (unitNo)

CONTAINS

!> Counts the lines of the file that contain `text`
FUNCTION CountLines(text) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: text
  !! text to look for
  INTEGER(I4B) :: ans
  !! number of lines
  CHARACTER(256) :: line, message
  INTEGER :: ios

  ans = 0
  REWIND (unitNo)
  readLines: DO
    READ (unitNo, "(A)", IOSTAT=ios, IOMSG=message) line
    IF (ios .NE. 0) EXIT readLines
    IF (INDEX(line, text) .GT. 0) ans = ans + 1
  END DO readLines
END FUNCTION CountLines

END PROGRAM main
