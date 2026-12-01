!============================!
!   Find fuel model column   !
!============================!
! FIRE-BASE $Id$
! External compatibility wrapper for FINDMOD_MOD's FINDMOD (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
function FINDMOD(JMOD,IPTR,ICLSS)
  use FINDMOD_MOD, only: FINDMOD_CHECKED => FINDMOD
  implicit none
  integer :: JMOD
  integer :: IPTR(ICLSS)
  integer :: ICLSS
  integer :: FINDMOD
  FINDMOD = FINDMOD_CHECKED(JMOD,IPTR,ICLSS)
  return
end function FINDMOD
