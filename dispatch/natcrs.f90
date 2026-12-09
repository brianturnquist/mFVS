!=======================!
!   dispatch : natcrs   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for the volume entries NATCRS, OCFVOL and OBFVOL
! (SP12). Callers import the names from this module, so the compiler
! checks their arguments. Each call goes to the implementation that the variant table binds at selection. Implementations:
! NATCRS_VVOLUME, OCFVOL_VVOLUME and OBFVOL_VVOLUME (the 22 U.S. variants,
! vvolume/fvsvol_vvolume.f90); NATCRS_ON, OCFVOL_ON and OBFVOL_ON (ON,
! canada/on/varvol_on.f90). BC uses neither.
! ON's NATCRS takes thirteen arguments with a different contract from the U.S.
! twenty-one, so it is not an implementation of NATCRS: it is dispatched under
! its own name, NATCRS_ARGS13, which ON's VOLS and the ON adapter in
! FMSVOL_BASE (bug 55) call, and a thirteen-argument call to NATCRS is
! rejected. No legacy external symbol remains: FMCROWW, the last external
! caller of NATCRS, was corrected for bug 82.
module NATCRS_MOD
  implicit none
  private

  public :: NATCRS, NATCRS_BIND, NATCRS_ARGS13, NATCRS_ARGS13_BIND, OCFVOL, OCFVOL_BIND, OBFVOL
  public :: OBFVOL_BIND

  public :: NATCRS_IFACE
  public :: NATCRS_ARGS13_IFACE
  public :: OCFVOL_IFACE
  public :: OBFVOL_IFACE

  abstract interface
    subroutine NATCRS_IFACE(TCF,MCF,SCF,BBFV,ISPC,D,H,TKILL,CRATIO,BARK,ITRNC,VMAX,BFMAX,RCULL,DECAY,WDSTMS,BIODRYIN,LIVEDEAD, &
        CTKFLG,BTKFLG,IT)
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
    end subroutine NATCRS_IFACE
    subroutine NATCRS_ARGS13_IFACE(VN,VM,BBFV,ISPC,D,H,TKILL,BARK,ITRNC,VMAX,CTKFLG,BTKFLG,IT)
      implicit none
      real :: VN
      real :: VM
      real :: BBFV
      integer :: ISPC
      real :: D
      real :: H
      logical :: TKILL
      real :: BARK
      integer :: ITRNC
      real :: VMAX
      logical :: CTKFLG
      logical :: BTKFLG
      integer :: IT
    end subroutine NATCRS_ARGS13_IFACE
    subroutine OCFVOL_IFACE(VN,VM,ISPC,D,H,TKILL,BARK,ITRNC,VMAX,LCONE,CTKFLG,IT)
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
    end subroutine OCFVOL_IFACE
    subroutine OBFVOL_IFACE(BBFV,ISPC,D,H,TKILL,BARK,ITRNC,VMAX,LCONE,BTKFLG,IT)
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
    end subroutine OBFVOL_IFACE
  end interface

  procedure(NATCRS_IFACE), pointer :: NATCRS_IMPL => null()
  procedure(NATCRS_ARGS13_IFACE), pointer :: NATCRS_ARGS13_IMPL => null()
  procedure(OCFVOL_IFACE), pointer :: OCFVOL_IMPL => null()
  procedure(OBFVOL_IFACE), pointer :: OBFVOL_IMPL => null()

contains

  subroutine NATCRS_BIND(IMPL)
    procedure(NATCRS_IFACE) :: IMPL
    NATCRS_IMPL => IMPL
  end subroutine NATCRS_BIND

  subroutine NATCRS(TCF,MCF,SCF,BBFV,ISPC,D,H,TKILL,CRATIO,BARK,ITRNC,VMAX,BFMAX,RCULL,DECAY,WDSTMS,BIODRYIN,LIVEDEAD,CTKFLG, &
      BTKFLG,IT)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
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
    if (.not.associated(NATCRS_IMPL)) call DISPATCH_UNBOUND('NATCRS')
    call NATCRS_IMPL(TCF,MCF,SCF,BBFV,ISPC,D,H,TKILL,CRATIO,BARK,ITRNC,VMAX,BFMAX,RCULL,DECAY,WDSTMS,BIODRYIN,LIVEDEAD,CTKFLG, &
        BTKFLG,IT)
  end subroutine NATCRS

  subroutine NATCRS_ARGS13_BIND(IMPL)
    procedure(NATCRS_ARGS13_IFACE) :: IMPL
    NATCRS_ARGS13_IMPL => IMPL
  end subroutine NATCRS_ARGS13_BIND

  subroutine NATCRS_ARGS13(VN,VM,BBFV,ISPC,D,H,TKILL,BARK,ITRNC,VMAX,CTKFLG,BTKFLG,IT)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    real :: VN
    real :: VM
    real :: BBFV
    integer :: ISPC
    real :: D
    real :: H
    logical :: TKILL
    real :: BARK
    integer :: ITRNC
    real :: VMAX
    logical :: CTKFLG
    logical :: BTKFLG
    integer :: IT
    if (.not.associated(NATCRS_ARGS13_IMPL)) call DISPATCH_UNBOUND('NATCRS_ARGS13')
    call NATCRS_ARGS13_IMPL(VN,VM,BBFV,ISPC,D,H,TKILL,BARK,ITRNC,VMAX,CTKFLG,BTKFLG,IT)
  end subroutine NATCRS_ARGS13

  subroutine OCFVOL_BIND(IMPL)
    procedure(OCFVOL_IFACE) :: IMPL
    OCFVOL_IMPL => IMPL
  end subroutine OCFVOL_BIND

  subroutine OCFVOL(VN,VM,ISPC,D,H,TKILL,BARK,ITRNC,VMAX,LCONE,CTKFLG,IT)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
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
    if (.not.associated(OCFVOL_IMPL)) call DISPATCH_UNBOUND('OCFVOL')
    call OCFVOL_IMPL(VN,VM,ISPC,D,H,TKILL,BARK,ITRNC,VMAX,LCONE,CTKFLG,IT)
  end subroutine OCFVOL

  subroutine OBFVOL_BIND(IMPL)
    procedure(OBFVOL_IFACE) :: IMPL
    OBFVOL_IMPL => IMPL
  end subroutine OBFVOL_BIND

  subroutine OBFVOL(BBFV,ISPC,D,H,TKILL,BARK,ITRNC,VMAX,LCONE,BTKFLG,IT)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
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
    if (.not.associated(OBFVOL_IMPL)) call DISPATCH_UNBOUND('OBFVOL')
    call OBFVOL_IMPL(BBFV,ISPC,D,H,TKILL,BARK,ITRNC,VMAX,LCONE,BTKFLG,IT)
  end subroutine OBFVOL

end module NATCRS_MOD
