!============================!
!   dispatch : dbsfmpf_ext   !
!============================!
! DISPATCH $Id$
! External compatibility wrapper for DBSFMPF_MOD's DBSFMPF (MOD12 + SP10). It
! keeps the legacy external symbol and argument types for callers outside the
! model and for callers not using the module. It is kept apart from the module
! so that no file uses a module it defines.
subroutine DBSFMPF(IYEAR,NPLT,SFLMSU,MFLMSU,SFLMTO,MFLMTO,SFTYPE,MFTYPE,SPTRCH,MPTRCH,TORCHI,CROWNI,CNPYHT,CNPYDNST,SMORTBA,MMORTBA,SMORTVOL,MMORTVOL,SPSMOKE,MPSMOKE,SFUELMOD,SFUELWT,FUELMOD,FUELWT,KODE)
  use DBSFMPF_MOD, only: DBSFMPF_CHECKED => DBSFMPF
  implicit none
  integer :: IYEAR
  character(len=26) :: NPLT
  real :: SFLMSU
  real :: MFLMSU
  real :: SFLMTO
  real :: MFLMTO
  character(len=8) :: SFTYPE
  character(len=8) :: MFTYPE
  real :: SPTRCH
  real :: MPTRCH
  real :: TORCHI
  real :: CROWNI
  integer :: CNPYHT
  real :: CNPYDNST
  integer :: SMORTBA
  integer :: MMORTBA
  integer :: SMORTVOL
  integer :: MMORTVOL
  real :: SPSMOKE
  real :: MPSMOKE
  integer :: SFUELMOD(4)
  real :: SFUELWT(4)
  integer :: FUELMOD(4)
  real :: FUELWT(4)
  integer :: KODE
  call DBSFMPF_CHECKED(IYEAR,NPLT,SFLMSU,MFLMSU,SFLMTO,MFLMTO,SFTYPE,MFTYPE,SPTRCH,MPTRCH,TORCHI,CROWNI,CNPYHT,CNPYDNST,SMORTBA,MMORTBA,SMORTVOL,MMORTVOL,SPSMOKE,MPSMOKE,SFUELMOD,SFUELWT,FUELMOD,FUELWT,KODE)
  return
end subroutine DBSFMPF
