!==================!
!   pg : fmppput   !
!==================!
! PG $Id$
! External compatibility wrappers for FMPPPUT_MOD's FMPPPUT (MOD13g). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine FMPPPUT(WK3,IPNT,ILIMIT)
  use FMPPPUT_MOD, only: FMPPPUT_CHECKED => FMPPPUT
  implicit none
  real :: WK3(*)
  integer :: IPNT
  integer :: ILIMIT
  call FMPPPUT_CHECKED(WK3,IPNT,ILIMIT)
  return
end subroutine FMPPPUT
