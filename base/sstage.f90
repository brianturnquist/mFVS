!======================================!
!   Classify stand structural stages   !
!======================================!
! BASE $Id$
! External compatibility wrappers for SSTAGE_MOD's SSTAGE, FMSSTAGE, SSTGHP,
! SSTGHTPA and UPDATECCCOEF (MOD13e). They keep the legacy external symbols and
! argument types for API clients and any caller not yet using the module.

subroutine SSTAGE(INBA,INICYCLE,LSUPRT)
  use SSTAGE_MOD, only: SSTAGE_CHECKED => SSTAGE
  implicit none
  integer :: INBA
  integer :: INICYCLE
  logical :: LSUPRT
  call SSTAGE_CHECKED(INBA,INICYCLE,LSUPRT)
  return
end subroutine SSTAGE

subroutine FMSSTAGE(FMTPA,FMCCM,FMPCT,FMSAW,FMSSD,FMGAP,FMSTCL,FMDBH,FPROB,FICR)
  use SSTAGE_MOD, only: FMSSTAGE_CHECKED => FMSSTAGE
  implicit none
  include 'PRGPRM.f90'
  include 'ARRAYS.f90'
  include 'CONTRL.f90'
  include 'OUTCOM.f90'
  include 'PLOT.f90'
  include 'SSTGMC.f90'
  include 'METRIC.f90'
  real :: FMTPA
  real :: FMCCM
  real :: FMPCT
  real :: FMSAW
  real :: FMSSD
  real :: FMGAP
  integer :: FMSTCL
  real :: FMDBH
  real :: FPROB(MAXTRE)
  integer :: FICR(MAXTRE)
  call FMSSTAGE_CHECKED(FMTPA,FMCCM,FMPCT,FMSAW,FMSSD,FMGAP,FMSTCL,FMDBH,FPROB,FICR)
  return
end subroutine FMSSTAGE

subroutine SSTGHP(I1,I2,INDEX,WK6,WK4,DBH,HT,TMPICR,ISP,TMPPRB,MAXTRE,MAXSP,DBHNOM,IHT,IHTS,IHTL, &
     & ICRB,MSP1,MSP2)
  use SSTAGE_MOD, only: SSTGHP_CHECKED => SSTGHP
  implicit none
  integer :: I1
  integer :: I2
  integer :: INDEX(MAXTRE)
  real :: WK6(MAXTRE)
  real :: WK4(MAXTRE)
  real :: DBH(MAXTRE)
  real :: HT(MAXTRE)
  integer :: TMPICR(MAXTRE)
  integer :: ISP(MAXTRE)
  real :: TMPPRB(MAXTRE)
  integer :: MAXTRE
  integer :: MAXSP
  real :: DBHNOM
  integer :: IHT
  integer :: IHTS
  integer :: IHTL
  integer :: ICRB
  integer :: MSP1
  integer :: MSP2
  call SSTGHP_CHECKED(I1,I2,INDEX,WK6,WK4,DBH,HT,TMPICR,ISP,TMPPRB,MAXTRE,MAXSP,DBHNOM,IHT,IHTS,&
     &IHTL,ICRB,MSP1,MSP2)
  return
end subroutine SSTGHP

subroutine SSTGHTPA(I1,I2,INDEX,TMPPRB,MAXTRE,STRTPA)
  use SSTAGE_MOD, only: SSTGHTPA_CHECKED => SSTGHTPA
  implicit none
  integer :: I1
  integer :: I2
  integer :: INDEX(MAXTRE)
  real :: TMPPRB(MAXTRE)
  integer :: MAXTRE
  real :: STRTPA
  call SSTGHTPA_CHECKED(I1,I2,INDEX,TMPPRB,MAXTRE,STRTPA)
  return
end subroutine SSTGHTPA

subroutine UPDATECCCOEF(INICYCLE,INBA)
  use SSTAGE_MOD, only: UPDATECCCOEF_CHECKED => UPDATECCCOEF
  implicit none
  integer :: INICYCLE
  integer :: INBA
  call UPDATECCCOEF_CHECKED(INICYCLE,INBA)
  return
end subroutine UPDATECCCOEF
