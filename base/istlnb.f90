!======================================!
!   Find the last nonblank character   !
!======================================!
! BASE $Id$
! External compatibility wrapper for ISTLNB_MOD's ISTLNB (MOD10a). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.
function ISTLNB(STRING)
  use ISTLNB_MOD, only: ISTLNB_CHECKED => ISTLNB
  implicit none
  character(len=*) :: STRING
  integer :: ISTLNB
  ISTLNB = ISTLNB_CHECKED(STRING)
  return
end function ISTLNB
