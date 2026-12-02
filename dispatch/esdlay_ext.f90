!===========================!
!   dispatch : esdlay_ext   !
!===========================!
! DISPATCH $Id$
! External compatibility wrapper for ESDLAY_MOD's ESDLAY (SP09 + MOD14). It
! keeps the legacy external symbol and argument types for callers outside the
! model and for callers not using the module. It is kept apart from the module
! so that no file uses a module it defines.
subroutine ESDLAY(ISPE,IAS,DRAW,DELAY)
  use ESDLAY_MOD, only: ESDLAY_CHECKED => ESDLAY
  implicit none
  integer :: ISPE
  integer :: IAS
  real :: DRAW
  real :: DELAY
  call ESDLAY_CHECKED(ISPE,IAS,DRAW,DELAY)
  return
end subroutine ESDLAY
