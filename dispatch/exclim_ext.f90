!===========================!
!   dispatch : exclim_ext   !
!===========================!
! DISPATCH $Id$
! External compatibility wrappers for EXCLIM_MOD's CLINIT, CLACTV, CLSETACTV,
! CLPUT, CLGET, CLIN, CLKEY, CLGMULT, CLMORTS, CLMAXDEN, CLAUESTB, CLSPVIAB
! (SP08 + MOD14). They keep the legacy external symbol and argument types for
! callers outside the model and for callers not using the module. They are kept
! apart from the module so that no file uses a module it defines.
subroutine CLINIT()
  use EXCLIM_MOD, only: CLINIT_CHECKED => CLINIT
  implicit none
  call CLINIT_CHECKED()
  return
end subroutine CLINIT

subroutine CLACTV(L)
  use EXCLIM_MOD, only: CLACTV_CHECKED => CLACTV
  implicit none
  logical :: L
  call CLACTV_CHECKED(L)
  return
end subroutine CLACTV

subroutine CLSETACTV(L)
  use EXCLIM_MOD, only: CLSETACTV_CHECKED => CLSETACTV
  implicit none
  logical :: L
  call CLSETACTV_CHECKED(L)
  return
end subroutine CLSETACTV

subroutine CLPUT(WK3,IPNT,ILIMIT)
  use EXCLIM_MOD, only: CLPUT_CHECKED => CLPUT
  implicit none
  real :: WK3(*)
  integer :: IPNT
  integer :: ILIMIT
  call CLPUT_CHECKED(WK3,IPNT,ILIMIT)
  return
end subroutine CLPUT

subroutine CLGET(WK3,IPNT,ILIMIT)
  use EXCLIM_MOD, only: CLGET_CHECKED => CLGET
  implicit none
  real :: WK3(*)
  integer :: IPNT
  integer :: ILIMIT
  call CLGET_CHECKED(WK3,IPNT,ILIMIT)
  return
end subroutine CLGET

subroutine CLIN(DEBUG,LKECHO)
  use EXCLIM_MOD, only: CLIN_CHECKED => CLIN
  implicit none
  logical :: DEBUG
  logical :: LKECHO
  call CLIN_CHECKED(DEBUG,LKECHO)
  return
end subroutine CLIN

subroutine CLKEY(IPAS,PASKEY)
  use EXCLIM_MOD, only: CLKEY_CHECKED => CLKEY
  implicit none
  integer :: IPAS
  character(len=8) :: PASKEY
  call CLKEY_CHECKED(IPAS,PASKEY)
  return
end subroutine CLKEY

subroutine CLGMULT(TREEMULT)
  use EXCLIM_MOD, only: CLGMULT_CHECKED => CLGMULT
  implicit none
  include 'PRGPRM.f90'
  real :: TREEMULT(MAXTRE)
  call CLGMULT_CHECKED(TREEMULT)
  return
end subroutine CLGMULT

subroutine CLMORTS()
  use EXCLIM_MOD, only: CLMORTS_CHECKED => CLMORTS
  implicit none
  call CLMORTS_CHECKED()
  return
end subroutine CLMORTS

subroutine CLMAXDEN(SDIDEF,XMAX)
  use EXCLIM_MOD, only: CLMAXDEN_CHECKED => CLMAXDEN
  implicit none
  include 'PRGPRM.f90'
  real :: SDIDEF(MAXSP)
  real :: XMAX
  call CLMAXDEN_CHECKED(SDIDEF,XMAX)
  return
end subroutine CLMAXDEN

subroutine CLAUESTB()
  use EXCLIM_MOD, only: CLAUESTB_CHECKED => CLAUESTB
  implicit none
  call CLAUESTB_CHECKED()
  return
end subroutine CLAUESTB

subroutine CLSPVIAB(ISP,VIA,IRC)
  use EXCLIM_MOD, only: CLSPVIAB_CHECKED => CLSPVIAB
  implicit none
  integer :: ISP
  real :: VIA
  integer :: IRC
  call CLSPVIAB_CHECKED(ISP,VIA,IRC)
  return
end subroutine CLSPVIAB
