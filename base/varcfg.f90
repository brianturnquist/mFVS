!==================================================!
!   base : varcfg_mod (runtime variant configuration)
!==================================================!
!     THESE VALUES ARE SET ONCE, BEFORE BINDING AND INITIALIZING THE
!     SELECTED DEFAULT. THE PRGPRM DIMENSIONS ARE STORAGE CAPACITIES.
module VARCFG_MOD
  implicit none
  private

  include 'PRGPRM.f90'

  integer, parameter, public :: FVS_NO_VARIANT = 5
  integer, parameter, public :: FVS_UNKNOWN_VARIANT = 6
  integer, parameter, public :: FVS_VARIANT_CONFLICT = 7
  character(len=2), public, protected :: CFG_VARIANTCD = '  '
  logical, public, protected :: CFG_LMETRICVAR = .false.
  integer, public, protected :: CFG_MAXSP = 0
  integer, public, protected :: CFG_MAXTRE = 0, CFG_MAXTP1 = 0, CFG_MAXPLT = 0
  integer, public, protected :: CFG_NSPSPE = 0, CFG_MXFRCDS = 0

  public :: NORMALIZE_VARIANT, VARIANT_SELECTED, SET_VARIANT_CONFIG

contains

  pure function NORMALIZE_VARIANT(TEXT) result(CODE)
    character(len=*), intent(in) :: TEXT
    character(len=2) :: CODE
    integer :: I, LETTER

    CODE = '  '
    if (len_trim(TEXT) /= len(CODE)) return
    do I = 1,len(CODE)
       LETTER = iachar(TEXT(I:I))
       if (LETTER >= iachar('a') .and. LETTER <= iachar('z')) LETTER = LETTER - iachar('a') + iachar('A')
       CODE(I:I) = achar(LETTER)
    end do
  end function NORMALIZE_VARIANT

  pure logical function VARIANT_SELECTED()
    VARIANT_SELECTED = CFG_VARIANTCD /= '  '
  end function VARIANT_SELECTED

  subroutine SET_VARIANT_CONFIG(CODE,METRIC,SPECIES,TREES,PLOTS,SPROUTING,FORESTS)
    use CONTRL_MOD, only: VARACD
    character(len=2), intent(in) :: CODE
    logical, intent(in) :: METRIC
    integer, intent(in) :: SPECIES,TREES,PLOTS,SPROUTING,FORESTS

    CFG_VARIANTCD = CODE
    CFG_LMETRICVAR = METRIC
    CFG_MAXSP = SPECIES
    CFG_MAXTRE = TREES
    CFG_MAXTP1 = TREES+1
    CFG_MAXPLT = PLOTS
    CFG_NSPSPE = SPROUTING
    CFG_MXFRCDS = FORESTS

    ! Set the initial report and restart field. CHGET can restore VARACD
    ! from a saved stand without changing the selected configuration.
    VARACD = CFG_VARIANTCD
  end subroutine SET_VARIANT_CONFIG

end module VARCFG_MOD
