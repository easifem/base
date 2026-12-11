!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Testing GetValue, reading one box from a TOML sub-table

PROGRAM main
USE BaseType, ONLY: BoundingBox_
USE BoundingBox_Method, ONLY: GetValue
USE BoundingBox_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_loads
USE tomlf, ONLY: toml_stat
USE tomlf, ONLY: toml_table
IMPLICIT NONE

CHARACTER(*), PARAMETER :: nl = NEW_LINE("a")
CHARACTER(*), PARAMETER :: limits = &
                           "xmin = -1.0"//nl//"xmax = 1.0"//nl// &
                           "ymin = 2.0"//nl//"ymax = 5.0"//nl// &
                           "zmin = 10.0"//nl//"zmax = 14.0"//nl

! Test 1: read the box from the sub-table given by key
BLOCK
  TYPE(toml_table), ALLOCATABLE :: table
  TYPE(BoundingBox_) :: obj
  LOGICAL(LGT) :: isFound
  INTEGER(I4B) :: stat
  isFound = .FALSE.
  stat = -100
  CALL toml_loads(table, "[box]"//nl//limits)
  CALL GetValue(table=table, key="box", VALUE=obj, isFound=isFound, &
                stat=stat)
  CALL OK(isFound, "GetValue r0: sub-table, isFound")
  CALL OK(stat .EQ. toml_stat%success, "GetValue r0: sub-table, stat")
  CALL OK(isSame(obj%box(1, 1:3), [-1.0_DFP, 2.0_DFP, 10.0_DFP]), &
          "GetValue r0: sub-table, lower limits")
  CALL OK(isSame(obj%box(2, 1:3), [1.0_DFP, 5.0_DFP, 14.0_DFP]), &
          "GetValue r0: sub-table, upper limits")
END BLOCK

! Test 2: an empty key reads the table itself
BLOCK
  TYPE(toml_table), ALLOCATABLE :: table
  TYPE(BoundingBox_) :: obj
  LOGICAL(LGT) :: isFound
  isFound = .FALSE.
  CALL toml_loads(table, limits)
  CALL GetValue(table=table, key="", VALUE=obj, isFound=isFound)
  CALL OK(isFound, "GetValue r0: empty key, isFound")
  CALL OK(isSame(obj%box(2, 1:3), [1.0_DFP, 5.0_DFP, 14.0_DFP]), &
          "GetValue r0: empty key, upper limits")
END BLOCK

! Test 3: a missing sub-table sets isFound to false and keeps the box
BLOCK
  TYPE(toml_table), ALLOCATABLE :: table
  TYPE(BoundingBox_) :: obj
  LOGICAL(LGT) :: isFound
  isFound = .TRUE.
  CALL Initiate(obj=obj, nsd=3_I4B, &
                lim=[0.0_DFP, 7.0_DFP, 0.0_DFP, 8.0_DFP, 0.0_DFP, 9.0_DFP])
  CALL toml_loads(table, "other = 1"//nl)
  CALL GetValue(table=table, key="box", VALUE=obj, isFound=isFound)
  CALL OK(.NOT. isFound, "GetValue r0: missing key, isFound")
  CALL OK(isSame(obj%box(2, 1:3), [7.0_DFP, 8.0_DFP, 9.0_DFP]), &
          "GetValue r0: missing key, box does not change")
END BLOCK

! Test 4: a key that is not a table sets isFound to false and stat
BLOCK
  TYPE(toml_table), ALLOCATABLE :: table
  TYPE(BoundingBox_) :: obj
  LOGICAL(LGT) :: isFound
  INTEGER(I4B) :: stat
  isFound = .TRUE.
  stat = 0
  CALL toml_loads(table, "box = 1"//nl)
  CALL GetValue(table=table, key="box", VALUE=obj, isFound=isFound, &
                stat=stat)
  CALL OK(.NOT. isFound, "GetValue r0: not a table, isFound")
  CALL OK(stat .EQ. toml_stat%type_mismatch, &
          "GetValue r0: not a table, stat")
END BLOCK

! Test 5: stat keeps the first error, the limit that failed is 0
BLOCK
  TYPE(toml_table), ALLOCATABLE :: table
  TYPE(BoundingBox_) :: obj
  INTEGER(I4B) :: stat
  stat = 0
  CALL toml_loads(table, &
                  "xmin = -1.0"//nl//"xmax = 'one'"//nl// &
                  "ymin = 2.0"//nl//"ymax = 5.0"//nl// &
                  "zmin = 10.0"//nl//"zmax = 14.0"//nl)
  CALL GetValue(table=table, key="", VALUE=obj, stat=stat)
  CALL OK(stat .EQ. toml_stat%type_mismatch, &
          "GetValue r0: wrong type, stat keeps the first error")
  CALL OK(isSame(obj%box(2, 1:3), [0.0_DFP, 5.0_DFP, 14.0_DFP]), &
          "GetValue r0: wrong type, upper limits")
END BLOCK

CONTAINS

PURE FUNCTION isSame(a, b) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(:)
  !! Computed values
  REAL(DFP), INTENT(IN) :: b(:)
  !! Expected values
  LOGICAL(LGT) :: ans
  !! True if the values are equal up to a tolerance
  ans = ALL(ABS(a - b) .LT. 1.0E-12_DFP)
END FUNCTION isSame

END PROGRAM main
