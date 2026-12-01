!==============================!
!   dispatch : exorganon_ext   !
!==============================!
! DISPATCH $Id$
! External compatibility wrappers for EXORGANON_MOD's ORIN, ORGTRIP, ORGTAB,
! GETORGV (SP08 + MOD14). They keep the legacy external symbol and argument
! types for callers outside the model and for callers not using the module.
! They are kept apart from the module so that no file uses a module it defines.
subroutine ORIN(DEBUG,LKECHO,LNOTRE)
  use EXORGANON_MOD, only: ORIN_CHECKED => ORIN
  implicit none
  logical :: DEBUG
  logical :: LKECHO
  logical :: LNOTRE
  call ORIN_CHECKED(DEBUG,LKECHO,LNOTRE)
  return
end subroutine ORIN

subroutine ORGTRIP(I,ITFN)
  use EXORGANON_MOD, only: ORGTRIP_CHECKED => ORGTRIP
  implicit none
  integer :: I
  integer :: ITFN
  call ORGTRIP_CHECKED(I,ITFN)
  return
end subroutine ORGTRIP

subroutine ORGTAB()
  use EXORGANON_MOD, only: ORGTAB_CHECKED => ORGTAB
  implicit none
  call ORGTAB_CHECKED()
  return
end subroutine ORGTAB

subroutine GETORGV(I,VALU)
  use EXORGANON_MOD, only: GETORGV_CHECKED => GETORGV
  implicit none
  integer :: I
  real :: VALU
  call GETORGV_CHECKED(I,VALU)
  return
end subroutine GETORGV
