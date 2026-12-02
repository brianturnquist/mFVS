!===========================!
!   dispatch : esinit_ext   !
!===========================!
! DISPATCH $Id$
! External compatibility wrappers for ESINIT_MOD's ESINIT, ESEZCR (SP09 +
! MOD14). They keep the legacy external symbol and argument types for callers
! outside the model and for callers not using the module. They are kept apart
! from the module so that no file uses a module it defines.
subroutine ESINIT()
  use ESINIT_MOD, only: ESINIT_CHECKED => ESINIT
  implicit none
  call ESINIT_CHECKED()
  return
end subroutine ESINIT

subroutine ESEZCR(JSTND,LKECHO)
  use ESINIT_MOD, only: ESEZCR_CHECKED => ESEZCR
  implicit none
  integer :: JSTND
  logical :: LKECHO
  call ESEZCR_CHECKED(JSTND,LKECHO)
  return
end subroutine ESEZCR
