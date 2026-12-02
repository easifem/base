!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: React_StartTabs and React_EndTabs, and a full group of tabs

PROGRAM main
USE GlobalData, ONLY: LF => CHAR_LF
USE MdEncode_Method, ONLY: React_EndTabItem
USE MdEncode_Method, ONLY: React_EndTabs
USE MdEncode_Method, ONLY: React_StartTabItem
USE MdEncode_Method, ONLY: React_StartTabs
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: opening tag of a group of tabs
BLOCK
  TYPE(String) :: ans

  ans = React_StartTabs()
  CALL OK(ans%chars() .EQ. "<Tabs>"//LF, "React_StartTabs")
END BLOCK

! Test 2: closing tag of a group of tabs
BLOCK
  TYPE(String) :: ans

  ans = React_EndTabs()
  CALL OK(ans%chars() .EQ. "</Tabs>"//LF, "React_EndTabs")
END BLOCK

! Test 3: a group with one tab
BLOCK
  TYPE(String) :: ans

  ans = React_StartTabs()
  ans = ans//React_StartTabItem(VALUE="1", label="First")
  ans = ans//"text"//LF
  ans = ans//React_EndTabItem()
  ans = ans//React_EndTabs()
  CALL OK(ans%chars() .EQ. &
          "<Tabs>"//LF// &
          '<TabItem value="1" label="First" >'//LF// &
          "text"//LF// &
          "</TabItem>"//LF// &
          "</Tabs>"//LF, "a group with one tab")
END BLOCK

END PROGRAM main
