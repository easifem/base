!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Find keys in an array of KeyValue_: IndexOf, .INDEX., .CONTAINS.

PROGRAM main
USE BaseType, ONLY: KeyValue_
USE GlobalData, ONLY: DFP
USE KeyValue_Method, ONLY: IndexOf
USE KeyValue_Method, ONLY: KeyValue
USE KeyValue_Method, ONLY: OPERATOR(.CONTAINS.)
USE KeyValue_Method, ONLY: OPERATOR(.EQ.)
USE KeyValue_Method, ONLY: OPERATOR(.INDEX.)
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(KeyValue_) :: dict(3)

dict(1) = KeyValue("E", 1.0_DFP)
dict(2) = KeyValue("nu", 0.3_DFP)
dict(3) = KeyValue("rho", 7.8_DFP)

! Test 1: .EQ. compares the key of one entry with a key
BLOCK
  CALL OK(dict(2) .EQ. "nu", "obj .EQ. char")
  CALL OK("nu" .EQ. dict(2), "char .EQ. obj")
  CALL OK(dict(2) .EQ. String("nu"), "obj .EQ. String")
  CALL OK(String("nu") .EQ. dict(2), "String .EQ. obj")
  CALL OK(.NOT. (dict(1) .EQ. "nu"), "obj .EQ. other key is false")
END BLOCK

! Test 2: IndexOf returns the position of the key, or 0
BLOCK
  CALL OK(IndexOf(dict, "E") .EQ. 1, "IndexOf char, first")
  CALL OK(IndexOf(dict, "rho") .EQ. 3, "IndexOf char, last")
  CALL OK(IndexOf(dict, String("nu")) .EQ. 2, "IndexOf String")
  CALL OK(IndexOf(dict, "G") .EQ. 0, "IndexOf missing key is 0")
  CALL OK((dict.INDEX."nu") .EQ. 2, ".INDEX. char")
  CALL OK((dict.INDEX.String("G")) .EQ. 0, ".INDEX. String, missing")
END BLOCK

! Test 3: .CONTAINS. tells if the key is in the array
BLOCK
  CALL OK(dict.CONTAINS."nu", "array .CONTAINS. char")
  CALL OK(dict.CONTAINS.String("rho"), "array .CONTAINS. String")
  CALL OK(.NOT. (dict.CONTAINS."G"), "array .CONTAINS. missing key")
  CALL OK("E" .CONTAINS.dict, "char .CONTAINS. array")
  CALL OK(String("E") .CONTAINS.dict, "String .CONTAINS. array")
  CALL OK(.NOT. ("G" .CONTAINS.dict), "char .CONTAINS. array, missing")
END BLOCK

END PROGRAM main
