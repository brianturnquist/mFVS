!========================!
!   dispatch : dbsfmpf   !
!========================!
! DISPATCH $Id$
! Per-variant dispatcher for DBSFMPF (MOD12 + SP10). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the
! program or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: DBSFMPF_METRIC (BC, ON); DBSFMPF_VDBSQLITE (AK, BM, CA, CI,
! CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS).
! dispatch/dbsfmpf_ext.f90 keeps the legacy external symbols (DBSFMPF) for
! callers outside the model.
module DBSFMPF_MOD
  implicit none
  private

  public :: DBSFMPF, DBSFMPF_BIND

  abstract interface
    subroutine DBSFMPF_IFACE(IYEAR,NPLT,SFLMSU,MFLMSU,SFLMTO,MFLMTO,SFTYPE,MFTYPE,SPTRCH,MPTRCH,TORCHI,CROWNI,CNPYHT,CNPYDNST,SMORTBA,MMORTBA,SMORTVOL,MMORTVOL,SPSMOKE,MPSMOKE,SFUELMOD,SFUELWT,FUELMOD,FUELWT,KODE)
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
    end subroutine DBSFMPF_IFACE
  end interface

  procedure(DBSFMPF_IFACE), pointer :: DBSFMPF_IMPL => null()

contains

  subroutine DBSFMPF_BIND(IMPL)
    procedure(DBSFMPF_IFACE) :: IMPL
    DBSFMPF_IMPL => IMPL
  end subroutine DBSFMPF_BIND

  subroutine DBSFMPF(IYEAR,NPLT,SFLMSU,MFLMSU,SFLMTO,MFLMTO,SFTYPE,MFTYPE,SPTRCH,MPTRCH,TORCHI,CROWNI,CNPYHT,CNPYDNST,SMORTBA,MMORTBA,SMORTVOL,MMORTVOL,SPSMOKE,MPSMOKE,SFUELMOD,SFUELWT,FUELMOD,FUELWT,KODE)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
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
    if (.not.associated(DBSFMPF_IMPL)) call DISPATCH_UNBOUND('DBSFMPF')
    call DBSFMPF_IMPL(IYEAR,NPLT,SFLMSU,MFLMSU,SFLMTO,MFLMTO,SFTYPE,MFTYPE,SPTRCH,MPTRCH,TORCHI,CROWNI,CNPYHT,CNPYDNST,SMORTBA,MMORTBA,SMORTVOL,MMORTVOL,SPSMOKE,MPSMOKE,SFUELMOD,SFUELWT,FUELMOD,FUELWT,KODE)
  end subroutine DBSFMPF

end module DBSFMPF_MOD
