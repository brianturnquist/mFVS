!================================!
!   Stand visualization: SVKEY   !
!================================!
! BASE $Id$
! External compatibility wrappers for SVKEY_MOD's SVKEY (MOD13d). It keeps the
! legacy external symbol and argument types for API clients and any caller not
! yet using the module.

subroutine SVKEY(KEYWRD,LNOTBK,ARRAY)
  use SVKEY_MOD, only: SVKEY_CHECKED => SVKEY
  implicit none
  character(len=8) :: KEYWRD
  logical :: LNOTBK(12)
  real :: ARRAY(12)
  call SVKEY_CHECKED(KEYWRD,LNOTBK,ARRAY)
  return
end subroutine SVKEY
