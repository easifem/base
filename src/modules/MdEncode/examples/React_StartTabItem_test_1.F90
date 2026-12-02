!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: React_StartTabItem and React_EndTabItem

PROGRAM main
USE GlobalData, ONLY: LF => CHAR_LF
USE MdEncode_Method, ONLY: React_EndTabItem
USE MdEncode_Method, ONLY: React_StartTabItem
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: opening tag of a tab
BLOCK
  TYPE(String) :: ans

  ans = React_StartTabItem(VALUE="1", label="First tab")
  CALL OK(ans%chars() .EQ. &
          '<TabItem value="1" label="First tab" >'//LF, &
          "React_StartTabItem")
END BLOCK

! Test 2: trailing blanks of the arguments are removed
BLOCK
  TYPE(String) :: ans

  ans = React_StartTabItem(VALUE="1   ", label="First tab   ")
  CALL OK(ans%chars() .EQ. &
          '<TabItem value="1" label="First tab" >'//LF, &
          "trailing blanks are removed")
END BLOCK

! Test 3: empty arguments
BLOCK
  TYPE(String) :: ans

  ans = React_StartTabItem(VALUE="", label="")
  CALL OK(ans%chars() .EQ. '<TabItem value="" label="" >'//LF, &
          "empty arguments")
END BLOCK

! Test 4: closing tag of a tab
BLOCK
  TYPE(String) :: ans

  ans = React_EndTabItem()
  CALL OK(ans%chars() .EQ. "</TabItem>"//LF, "React_EndTabItem")
END BLOCK

END PROGRAM main
