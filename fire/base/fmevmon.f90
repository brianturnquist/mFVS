!=========================!
!   fire/base : fmevmon   !
!=========================!
! FIRE-BASE $Id$
! External compatibility wrappers for FMEVMON_MOD's FMEVMON, FMEVFLM, FMEVMRT,
! FMEVFMD, FMEVCWD, FMEVSNG, FMEVSAL, FMEVTYP, FMTREM, FMEVTBM, FMEVSRT,
! FMEVRIN, FMEVCARB, FMDWD, FMEVMSN and FMEVLSF (SP11 + MOD14). They keep the
! legacy external symbol and argument types for any caller not using the
! module.
subroutine FMEVMON()
  use FMEVMON_MOD, only: FMEVMON_CHECKED => FMEVMON
  implicit none
  call FMEVMON_CHECKED()
  return
end subroutine FMEVMON

subroutine FMEVFLM(RVAL,II,IRC)
  use FMEVMON_MOD, only: FMEVFLM_CHECKED => FMEVFLM
  implicit none
  real :: RVAL
  integer :: II
  integer :: IRC
  call FMEVFLM_CHECKED(RVAL,II,IRC)
  return
end subroutine FMEVFLM

subroutine FMEVMRT(RVAL,II,IRC)
  use FMEVMON_MOD, only: FMEVMRT_CHECKED => FMEVMRT
  implicit none
  real :: RVAL
  integer :: II
  integer :: IRC
  call FMEVMRT_CHECKED(RVAL,II,IRC)
  return
end subroutine FMEVMRT

subroutine FMEVFMD(RVAL,II,III,IRC)
  use FMEVMON_MOD, only: FMEVFMD_CHECKED => FMEVFMD
  implicit none
  real :: RVAL
  integer :: II
  integer :: III
  integer :: IRC
  call FMEVFMD_CHECKED(RVAL,II,III,IRC)
  return
end subroutine FMEVFMD

subroutine FMEVCWD(RVAL,ILO,IHI,IRC)
  use FMEVMON_MOD, only: FMEVCWD_CHECKED => FMEVCWD
  implicit none
  real :: RVAL
  integer :: ILO
  integer :: IHI
  integer :: IRC
  call FMEVCWD_CHECKED(RVAL,ILO,IHI,IRC)
  return
end subroutine FMEVCWD

subroutine FMEVSNG(RVAL,IX,JX,KX,XLDBH,XHDBH,XLHT,XHHT,IRC)
  use FMEVMON_MOD, only: FMEVSNG_CHECKED => FMEVSNG
  implicit none
  real :: RVAL
  integer :: IX
  integer :: JX
  integer :: KX
  real :: XLDBH
  real :: XHDBH
  real :: XLHT
  real :: XHHT
  integer :: IRC
  call FMEVSNG_CHECKED(RVAL,IX,JX,KX,XLDBH,XHDBH,XLHT,XHHT,IRC)
  return
end subroutine FMEVSNG

subroutine FMEVSAL(RVAL,JX,XLDBH,XHDBH,IRC)
  use FMEVMON_MOD, only: FMEVSAL_CHECKED => FMEVSAL
  implicit none
  real :: RVAL
  integer :: JX
  real :: XLDBH
  real :: XHDBH
  integer :: IRC
  call FMEVSAL_CHECKED(RVAL,JX,XLDBH,XHDBH,IRC)
  return
end subroutine FMEVSAL

subroutine FMEVTYP(RVAL,II,IRC)
  use FMEVMON_MOD, only: FMEVTYP_CHECKED => FMEVTYP
  implicit none
  real :: RVAL
  integer :: II
  integer :: IRC
  call FMEVTYP_CHECKED(RVAL,II,IRC)
  return
end subroutine FMEVTYP

subroutine FMTREM(DSNG1,SSNG1,CRREM)
  use FMEVMON_MOD, only: FMTREM_CHECKED => FMTREM
  implicit none
  include 'PRGPRM.f90'
  real :: DSNG1(MAXTRE)
  real :: SSNG1(MAXTRE)
  real :: CRREM(MAXTRE)
  call FMTREM_CHECKED(DSNG1,SSNG1,CRREM)
  return
end subroutine FMTREM

subroutine FMEVTBM(RVAL,ISTAND,ITYP,IPART,JX,XLDBH,XHDBH,XLHT,XHHT,IRC)
  use FMEVMON_MOD, only: FMEVTBM_CHECKED => FMEVTBM
  implicit none
  real :: RVAL
  integer :: ISTAND
  integer :: ITYP
  integer :: IPART
  integer :: JX
  real :: XLDBH
  real :: XHDBH
  real :: XLHT
  real :: XHHT
  integer :: IRC
  call FMEVTBM_CHECKED(RVAL,ISTAND,ITYP,IPART,JX,XLDBH,XHDBH,XLHT,XHHT,IRC)
  return
end subroutine FMEVTBM

subroutine FMEVSRT(RVAL,II,IRC)
  use FMEVMON_MOD, only: FMEVSRT_CHECKED => FMEVSRT
  implicit none
  real :: RVAL
  integer :: II
  integer :: IRC
  call FMEVSRT_CHECKED(RVAL,II,IRC)
  return
end subroutine FMEVSRT

subroutine FMEVRIN(RVAL,II,IRC)
  use FMEVMON_MOD, only: FMEVRIN_CHECKED => FMEVRIN
  implicit none
  real :: RVAL
  integer :: II
  integer :: IRC
  call FMEVRIN_CHECKED(RVAL,II,IRC)
  return
end subroutine FMEVRIN

subroutine FMEVCARB(RVAL,II,IRC)
  use FMEVMON_MOD, only: FMEVCARB_CHECKED => FMEVCARB
  implicit none
  real :: RVAL
  integer :: II
  integer :: IRC
  call FMEVCARB_CHECKED(RVAL,II,IRC)
  return
end subroutine FMEVCARB

subroutine FMDWD(RVAL,IX,JX,ILO,IHI,IRC)
  use FMEVMON_MOD, only: FMDWD_CHECKED => FMDWD
  implicit none
  real :: RVAL
  integer :: IX
  integer :: JX
  integer :: ILO
  integer :: IHI
  integer :: IRC
  call FMDWD_CHECKED(RVAL,IX,JX,ILO,IHI,IRC)
  return
end subroutine FMDWD

subroutine FMEVMSN(RVAL)
  use FMEVMON_MOD, only: FMEVMSN_CHECKED => FMEVMSN
  implicit none
  real :: RVAL
  call FMEVMSN_CHECKED(RVAL)
  return
end subroutine FMEVMSN

subroutine FMEVLSF(RVAL,II,IRC)
  use FMEVMON_MOD, only: FMEVLSF_CHECKED => FMEVLSF
  implicit none
  real :: RVAL
  integer :: II
  integer :: IRC
  call FMEVLSF_CHECKED(RVAL,II,IRC)
  return
end subroutine FMEVLSF
