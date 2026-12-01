!=========================!
!   dispatch : htgf_ext   !
!=========================!
! DISPATCH $Id$
! External compatibility wrappers for HTGF_MOD's HTGF, HTCONS (MOD12 + SP10).
! They keep the legacy external symbol and argument types for callers outside
! the model and for callers not using the module. They are kept apart from the
! module so that no file uses a module it defines.
subroutine HTGF()
  use HTGF_MOD, only: HTGF_CHECKED => HTGF
  implicit none
  call HTGF_CHECKED()
  return
end subroutine HTGF

subroutine HTCONS()
  use HTGF_MOD, only: HTCONS_CHECKED => HTCONS
  implicit none
  call HTCONS_CHECKED()
  return
end subroutine HTCONS
