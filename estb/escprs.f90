!===================!
!   estb : escprs   !
!===================!
! ESTB $Id$
! External compatibility wrapper for ESCPRS_MOD's ESCPRS (SP09 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine ESCPRS(ITRGT,DEBUG)
  use ESCPRS_MOD, only: ESCPRS_CHECKED => ESCPRS
  implicit none
  integer :: ITRGT
  logical :: DEBUG
  call ESCPRS_CHECKED(ITRGT,DEBUG)
  return
end subroutine ESCPRS
