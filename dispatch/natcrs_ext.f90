!===========================!
!   dispatch : natcrs_ext   !
!===========================!
! DISPATCH $Id$
! External compatibility wrappers for NATCRS_MOD's NATCRS, OCFVOL, OBFVOL,
! GETEQN (SP12). They keep the legacy external symbol and argument types for
! callers outside the model and for callers not using the module (GETEQN's
! strings are assumed-length, as its implementations declare 10 and 11
! characters). They are kept apart from the module so that no file uses a
! module it defines. In ON the legacy NATCRS has the U.S. contract and no
! implementation is bound to it.
subroutine NATCRS(TCF,MCF,SCF,BBFV,ISPC,D,H,TKILL,CRATIO,BARK,ITRNC,VMAX,BFMAX,RCULL,DECAY,WDSTMS,BIODRYIN,LIVEDEAD,CTKFLG,BTKFLG,IT)
  use NATCRS_MOD, only: NATCRS_CHECKED => NATCRS
  implicit none
  real :: TCF
  real :: MCF
  real :: SCF
  real :: BBFV
  integer :: ISPC
  real :: D
  real :: H
  logical :: TKILL
  integer :: CRATIO
  real :: BARK
  integer :: ITRNC
  real :: VMAX
  real :: BFMAX
  real :: RCULL
  integer :: DECAY
  integer :: WDSTMS
  real :: BIODRYIN(15)
  character(len=1) :: LIVEDEAD
  logical :: CTKFLG
  logical :: BTKFLG
  integer :: IT
  call NATCRS_CHECKED(TCF,MCF,SCF,BBFV,ISPC,D,H,TKILL,CRATIO,BARK,ITRNC,VMAX,BFMAX,RCULL,DECAY,WDSTMS,BIODRYIN,LIVEDEAD,CTKFLG,BTKFLG,IT)
  return
end subroutine NATCRS

subroutine OCFVOL(VN,VM,ISPC,D,H,TKILL,BARK,ITRNC,VMAX,LCONE,CTKFLG,IT)
  use NATCRS_MOD, only: OCFVOL_CHECKED => OCFVOL
  implicit none
  real :: VN
  real :: VM
  integer :: ISPC
  real :: D
  real :: H
  logical :: TKILL
  real :: BARK
  integer :: ITRNC
  real :: VMAX
  logical :: LCONE
  logical :: CTKFLG
  integer :: IT
  call OCFVOL_CHECKED(VN,VM,ISPC,D,H,TKILL,BARK,ITRNC,VMAX,LCONE,CTKFLG,IT)
  return
end subroutine OCFVOL

subroutine OBFVOL(BBFV,ISPC,D,H,TKILL,BARK,ITRNC,VMAX,LCONE,BTKFLG,IT)
  use NATCRS_MOD, only: OBFVOL_CHECKED => OBFVOL
  implicit none
  real :: BBFV
  integer :: ISPC
  real :: D
  real :: H
  logical :: TKILL
  real :: BARK
  integer :: ITRNC
  real :: VMAX
  logical :: LCONE
  logical :: BTKFLG
  integer :: IT
  call OBFVOL_CHECKED(BBFV,ISPC,D,H,TKILL,BARK,ITRNC,VMAX,LCONE,BTKFLG,IT)
  return
end subroutine OBFVOL

subroutine GETEQN(ISPC,D,H,EQNC,EQNB,TDIBC,TDIBB)
  use NATCRS_MOD, only: GETEQN_CHECKED => GETEQN
  implicit none
  integer :: ISPC
  real :: D
  real :: H
  character(len=*) :: EQNC
  character(len=*) :: EQNB
  real :: TDIBC
  real :: TDIBB
  call GETEQN_CHECKED(ISPC,D,H,EQNC,EQNB,TDIBC,TDIBB)
  return
end subroutine GETEQN
