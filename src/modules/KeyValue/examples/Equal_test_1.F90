!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Compare, search and display a KeyValue_ whose key is not set

PROGRAM main
USE BaseType, ONLY: KeyValue_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE KeyValue_Method, ONLY: Display
USE KeyValue_Method, ONLY: IndexOf
USE KeyValue_Method, ONLY: KeyValue
USE KeyValue_Method, ONLY: OPERATOR(.CONTAINS.)
USE KeyValue_Method, ONLY: OPERATOR(.EQ.)
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(KeyValue_) :: dict(2)
TYPE(String) :: noKey

! dict(1) and noKey are left without a key
dict(2) = KeyValue("nu", 0.3_DFP)

! Test 1: an entry without a key is equal to no key, not even to ""
BLOCK
  CALL OK(.NOT. (dict(1) .EQ. "nu"), "no key .EQ. char")
  CALL OK(.NOT. (dict(1) .EQ. ""), "no key .EQ. empty char")
  CALL OK(.NOT. ("" .EQ. dict(1)), "empty char .EQ. no key")
  CALL OK(.NOT. (dict(1) .EQ. String("")), "no key .EQ. empty String")
  CALL OK(.NOT. (String("") .EQ. dict(1)), "empty String .EQ. no key")
END BLOCK

! Test 2: a String that is not set is equal to no key
BLOCK
  CALL OK(.NOT. (dict(1) .EQ. noKey), "no key .EQ. unset String")
  CALL OK(.NOT. (noKey .EQ. dict(1)), "unset String .EQ. no key")
  CALL OK(.NOT. (dict(2) .EQ. noKey), "key .EQ. unset String")
  CALL OK(.NOT. (noKey .EQ. dict(2)), "unset String .EQ. key")
END BLOCK

! Test 3: a search skips the entry without a key
BLOCK
  CALL OK(IndexOf(dict, "nu") .EQ. 2, "IndexOf skips no key")
  CALL OK(IndexOf(dict, "") .EQ. 0, "IndexOf empty key is 0")
  CALL OK(dict.CONTAINS."nu", ".CONTAINS. skips no key")
END BLOCK

! Test 4: Display prints an empty key
BLOCK
  INTEGER(I4B) :: unitNo
  CHARACTER(LEN=80) :: line

  OPEN (NEWUNIT=unitNo, STATUS="SCRATCH", ACTION="READWRITE")
  CALL Display(dict(1), "", UnitNo=unitNo)
  REWIND (unitNo)
  READ (unitNo, "(A)") line
  CLOSE (unitNo)
  CALL OK(INDEX(line, "Rank0") .GT. 0, "Display prints the data kind")
END BLOCK

END PROGRAM main
