!=========================!
!   dispatch : dbssumry   !
!=========================!
! DISPATCH $Id$
! Per-variant dispatcher for DBSSUMRY, DBSSUMRY2 (MOD12 + SP10). Callers
! import the names from this module, so the compiler checks their arguments.
! Each call goes to the implementation that the variant table binds at selection. Implementations: DBSSUMRY_METRIC (BC, ON);
! DBSSUMRY_VDBSQLITE (AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC,
! OP, PN, SN, SO, TT, UT, WC, WS). DBSSUMRY has implementations with different
! argument lists, so its name is a generic interface with one specific per
! argument list and no legacy external symbol; each variant binds only the
! specific its implementation has. dispatch/dbssumry_ext.f90 keeps the legacy
! external symbols (DBSSUMRY2) for callers outside the model.
module DBSSUMRY_MOD
  implicit none
  private

  public :: DBSSUMRY, DBSSUMRY_ARGS28_BIND, DBSSUMRY_ARGS30_BIND, DBSSUMRY2
  public :: DBSSUMRY2_BIND

  public :: DBSSUMRY_ARGS28_IFACE
  public :: DBSSUMRY_ARGS30_IFACE
  public :: DBSSUMRY2_IFACE

  abstract interface
    subroutine DBSSUMRY_ARGS28_IFACE(IYEAR,IAGE,NPLT,ITPA,IBA,ISDI,ICCF,ITOPHT,FQMD,ITCUFT,IMCUFT,IBDFT,IRTPA,IRTCUFT,IRMCUFT, &
        IRBDFT,IATBA,IATSDI,IATCCF,IATTOPHT,FATQMD,IPRDLEN,IACC,IMORT,YMAI,IFORTP,ISZCL,ISTCL)
      implicit none
      integer :: IYEAR
      integer :: IAGE
      character(len=*) :: NPLT
      integer :: ITPA
      integer :: IBA
      integer :: ISDI
      integer :: ICCF
      integer :: ITOPHT
      real :: FQMD
      integer :: ITCUFT
      integer :: IMCUFT
      integer :: IBDFT
      integer :: IRTPA
      integer :: IRTCUFT
      integer :: IRMCUFT
      integer :: IRBDFT
      integer :: IATBA
      integer :: IATSDI
      integer :: IATCCF
      integer :: IATTOPHT
      real :: FATQMD
      integer :: IPRDLEN
      integer :: IACC
      integer :: IMORT
      real :: YMAI
      integer :: IFORTP
      integer :: ISZCL
      integer :: ISTCL
    end subroutine DBSSUMRY_ARGS28_IFACE
    subroutine DBSSUMRY_ARGS30_IFACE(IYEAR,IAGE,NPLT,ITPA,IBA,ISDI,ICCF,ITOPHT,FQMD,ITCUFT,IMCUFT,ISCUFT,IBDFT,IRTPA,IRTCUFT, &
        IRMCUFT,IRSCUFT,IRBDFT,IATBA,IATSDI,IATCCF,IATTOPHT,FATQMD,IPRDLEN,IACC,IMORT,YMAI,IFORTP,ISZCL,ISTCL)
      implicit none
      integer :: IYEAR
      integer :: IAGE
      character(len=*) :: NPLT
      integer :: ITPA
      integer :: IBA
      integer :: ISDI
      integer :: ICCF
      integer :: ITOPHT
      real :: FQMD
      integer :: ITCUFT
      integer :: IMCUFT
      integer :: ISCUFT
      integer :: IBDFT
      integer :: IRTPA
      integer :: IRTCUFT
      integer :: IRMCUFT
      integer :: IRSCUFT
      integer :: IRBDFT
      integer :: IATBA
      integer :: IATSDI
      integer :: IATCCF
      integer :: IATTOPHT
      real :: FATQMD
      integer :: IPRDLEN
      integer :: IACC
      integer :: IMORT
      real :: YMAI
      integer :: IFORTP
      integer :: ISZCL
      integer :: ISTCL
    end subroutine DBSSUMRY_ARGS30_IFACE
    subroutine DBSSUMRY2_IFACE()
      implicit none
    end subroutine DBSSUMRY2_IFACE
  end interface

  procedure(DBSSUMRY_ARGS28_IFACE), pointer :: DBSSUMRY_ARGS28_IMPL => null()
  procedure(DBSSUMRY_ARGS30_IFACE), pointer :: DBSSUMRY_ARGS30_IMPL => null()
  procedure(DBSSUMRY2_IFACE), pointer :: DBSSUMRY2_IMPL => null()

  interface DBSSUMRY
    module procedure DBSSUMRY_ARGS28
    module procedure DBSSUMRY_ARGS30
  end interface

contains

  subroutine DBSSUMRY_ARGS28_BIND(IMPL)
    procedure(DBSSUMRY_ARGS28_IFACE) :: IMPL
    DBSSUMRY_ARGS28_IMPL => IMPL
  end subroutine DBSSUMRY_ARGS28_BIND

  subroutine DBSSUMRY_ARGS28(IYEAR,IAGE,NPLT,ITPA,IBA,ISDI,ICCF,ITOPHT,FQMD,ITCUFT,IMCUFT,IBDFT,IRTPA,IRTCUFT,IRMCUFT,IRBDFT, &
      IATBA,IATSDI,IATCCF,IATTOPHT,FATQMD,IPRDLEN,IACC,IMORT,YMAI,IFORTP,ISZCL,ISTCL)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: IYEAR
    integer :: IAGE
    character(len=*) :: NPLT
    integer :: ITPA
    integer :: IBA
    integer :: ISDI
    integer :: ICCF
    integer :: ITOPHT
    real :: FQMD
    integer :: ITCUFT
    integer :: IMCUFT
    integer :: IBDFT
    integer :: IRTPA
    integer :: IRTCUFT
    integer :: IRMCUFT
    integer :: IRBDFT
    integer :: IATBA
    integer :: IATSDI
    integer :: IATCCF
    integer :: IATTOPHT
    real :: FATQMD
    integer :: IPRDLEN
    integer :: IACC
    integer :: IMORT
    real :: YMAI
    integer :: IFORTP
    integer :: ISZCL
    integer :: ISTCL
    if (.not.associated(DBSSUMRY_ARGS28_IMPL)) call DISPATCH_UNBOUND('DBSSUMRY')
    call DBSSUMRY_ARGS28_IMPL(IYEAR,IAGE,NPLT,ITPA,IBA,ISDI,ICCF,ITOPHT,FQMD,ITCUFT,IMCUFT,IBDFT,IRTPA,IRTCUFT,IRMCUFT,IRBDFT, &
        IATBA,IATSDI,IATCCF,IATTOPHT,FATQMD,IPRDLEN,IACC,IMORT,YMAI,IFORTP,ISZCL,ISTCL)
  end subroutine DBSSUMRY_ARGS28

  subroutine DBSSUMRY_ARGS30_BIND(IMPL)
    procedure(DBSSUMRY_ARGS30_IFACE) :: IMPL
    DBSSUMRY_ARGS30_IMPL => IMPL
  end subroutine DBSSUMRY_ARGS30_BIND

  subroutine DBSSUMRY_ARGS30(IYEAR,IAGE,NPLT,ITPA,IBA,ISDI,ICCF,ITOPHT,FQMD,ITCUFT,IMCUFT,ISCUFT,IBDFT,IRTPA,IRTCUFT,IRMCUFT, &
      IRSCUFT,IRBDFT,IATBA,IATSDI,IATCCF,IATTOPHT,FATQMD,IPRDLEN,IACC,IMORT,YMAI,IFORTP,ISZCL,ISTCL)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: IYEAR
    integer :: IAGE
    character(len=*) :: NPLT
    integer :: ITPA
    integer :: IBA
    integer :: ISDI
    integer :: ICCF
    integer :: ITOPHT
    real :: FQMD
    integer :: ITCUFT
    integer :: IMCUFT
    integer :: ISCUFT
    integer :: IBDFT
    integer :: IRTPA
    integer :: IRTCUFT
    integer :: IRMCUFT
    integer :: IRSCUFT
    integer :: IRBDFT
    integer :: IATBA
    integer :: IATSDI
    integer :: IATCCF
    integer :: IATTOPHT
    real :: FATQMD
    integer :: IPRDLEN
    integer :: IACC
    integer :: IMORT
    real :: YMAI
    integer :: IFORTP
    integer :: ISZCL
    integer :: ISTCL
    if (.not.associated(DBSSUMRY_ARGS30_IMPL)) call DISPATCH_UNBOUND('DBSSUMRY')
    call DBSSUMRY_ARGS30_IMPL(IYEAR,IAGE,NPLT,ITPA,IBA,ISDI,ICCF,ITOPHT,FQMD,ITCUFT,IMCUFT,ISCUFT,IBDFT,IRTPA,IRTCUFT,IRMCUFT, &
        IRSCUFT,IRBDFT,IATBA,IATSDI,IATCCF,IATTOPHT,FATQMD,IPRDLEN,IACC,IMORT,YMAI,IFORTP,ISZCL,ISTCL)
  end subroutine DBSSUMRY_ARGS30

  subroutine DBSSUMRY2_BIND(IMPL)
    procedure(DBSSUMRY2_IFACE) :: IMPL
    DBSSUMRY2_IMPL => IMPL
  end subroutine DBSSUMRY2_BIND

  subroutine DBSSUMRY2()
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    if (.not.associated(DBSSUMRY2_IMPL)) call DISPATCH_UNBOUND('DBSSUMRY2')
    call DBSSUMRY2_IMPL()
  end subroutine DBSSUMRY2

end module DBSSUMRY_MOD
