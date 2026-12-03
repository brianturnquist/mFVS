!==================!
!   pg : fmppget   !
!==================!
! PG $Id$
! External compatibility wrappers for FMPPGET_MOD's FMPPGET (MOD13g). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine FMPPGET(WK3,IPNT,ILIMIT)
  use FMPPGET_MOD, only: FMPPGET_CHECKED => FMPPGET
  implicit none
  real :: WK3(*)
  integer :: IPNT
  integer :: ILIMIT
  call FMPPGET_CHECKED(WK3,IPNT,ILIMIT)
  return
end subroutine FMPPGET
