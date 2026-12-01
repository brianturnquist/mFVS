!=========================!
!   dispatch : dunn_ext   !
!=========================!
! DISPATCH $Id$
! External compatibility wrappers for DUNN_MOD's DUNN, GETDUNN (MOD12 + SP10).
! They keep the legacy external symbol and argument types for callers outside
! the model and for callers not using the module. They are kept apart from the
! module so that no file uses a module it defines.
subroutine DUNN(SS)
  use DUNN_MOD, only: DUNN_CHECKED => DUNN
  implicit none
  real :: SS
  call DUNN_CHECKED(SS)
  return
end subroutine DUNN

subroutine GETDUNN(XST2)
  use DUNN_MOD, only: GETDUNN_CHECKED => GETDUNN
  implicit none
  real :: XST2(8)
  call GETDUNN_CHECKED(XST2)
  return
end subroutine GETDUNN
