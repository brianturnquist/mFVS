!===================================!
!   Convert keywords to uppercase   !
!===================================!
! BASE $Id$
! External compatibility wrapper for UPKEY_MOD's UPKEY (MOD10a). It keeps the
! legacy external symbol and argument types for API clients and any caller not
! yet using the module.
subroutine UPKEY(KEYWRD)
  use UPKEY_MOD, only: UPKEY_CHECKED => UPKEY
  implicit none
  character(len=8) :: KEYWRD
  call UPKEY_CHECKED(KEYWRD)
  return
end subroutine UPKEY
