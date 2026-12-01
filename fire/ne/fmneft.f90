!======================!
!   fire/ne : fmneft   !
!======================!
! FIRE-NE $Id$
! External compatibility wrapper for FMNEFT_MOD's FMNEFT (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine FMNEFT(IFFEFT)
  use FMNEFT_MOD, only: FMNEFT_CHECKED => FMNEFT
  implicit none
  integer :: IFFEFT
  call FMNEFT_CHECKED(IFFEFT)
  return
end subroutine FMNEFT
