!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Testing GetValue, array elements that are not tables

PROGRAM main
USE BaseType, ONLY: BoundingBox_
USE BoundingBox_Method, ONLY: GetValue
USE BoundingBox_Method, ONLY: isEmpty
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_loads
USE tomlf, ONLY: toml_stat
USE tomlf, ONLY: toml_table
IMPLICIT NONE

CHARACTER(*), PARAMETER :: nl = NEW_LINE("a")

! Test 1: an array of numbers gives an error status and empty boxes
BLOCK
  TYPE(toml_table), ALLOCATABLE :: table
  TYPE(BoundingBox_), ALLOCATABLE :: obj(:)
  LOGICAL(LGT) :: isFound
  INTEGER(I4B) :: stat
  isFound = .FALSE.
  stat = 0
  CALL toml_loads(table, "boxes = [1.0, 2.0]"//nl)
  CALL GetValue(table=table, key="boxes", VALUE=obj, isFound=isFound, &
                stat=stat)
  CALL OK(isFound, "GetValue r1: array of numbers, isFound")
  CALL OK(stat .EQ. toml_stat%type_mismatch, &
          "GetValue r1: array of numbers, stat")
  CALL OK(SIZE(obj) .EQ. 2, "GetValue r1: array of numbers, size")
  CALL OK(isEmpty(obj(1)) .AND. isEmpty(obj(2)), &
          "GetValue r1: array of numbers, empty boxes")
END BLOCK

! Test 2: a table after the wrong element is read, stat keeps the error
BLOCK
  TYPE(toml_table), ALLOCATABLE :: table
  TYPE(BoundingBox_), ALLOCATABLE :: obj(:)
  INTEGER(I4B) :: stat
  stat = 0
  CALL toml_loads(table, &
                  "boxes = [1.0, {xmin=0.0, xmax=1.0, ymin=0.0, " // &
                  "ymax=2.0, zmin=0.0, zmax=3.0}]"//nl)
  CALL GetValue(table=table, key="boxes", VALUE=obj, stat=stat)
  CALL OK(stat .EQ. toml_stat%type_mismatch, &
          "GetValue r1: mixed array, stat keeps the first error")
  CALL OK(isEmpty(obj(1)), "GetValue r1: mixed array, first box is empty")
  CALL OK(ALL(ABS(obj(2)%l - [1.0_DFP, 2.0_DFP, 3.0_DFP]) &
              .LT. 1.0E-12_DFP), "GetValue r1: mixed array, second box")
END BLOCK

END PROGRAM main
