!============================================!
!   Select the configuration for this process
!============================================!
module VARIANT_SELECTION_MOD
  use VARCFG_MOD, only: CFG_VARIANTCD, NORMALIZE_VARIANT, VARIANT_SELECTED, &
       &FVS_NO_VARIANT, FVS_UNKNOWN_VARIANT, FVS_VARIANT_CONFLICT
  use VARIANT_DEFAULTS_MOD, only: INITIALIZE_VARIANT
  implicit none
  private
  public :: FVS_SELECT_VARIANT, SELECT_COMMAND_LINE_VARIANT

contains

  subroutine FVS_SELECT_VARIANT(TEXT,STATUS)
    character(len=*), intent(in) :: TEXT
    integer, intent(out) :: STATUS
    character(len=2) :: CODE
    logical :: FOUND

    CODE = NORMALIZE_VARIANT(TEXT)
    if (CODE == '  ') then
       STATUS = FVS_UNKNOWN_VARIANT
    else if (VARIANT_SELECTED()) then
       STATUS = 0
       if (CODE /= CFG_VARIANTCD) STATUS = FVS_VARIANT_CONFLICT
    else
       call INITIALIZE_VARIANT(CODE,FOUND)
       STATUS = 0
       if (.not.FOUND) STATUS = FVS_UNKNOWN_VARIANT
    end if
  end subroutine FVS_SELECT_VARIANT

  subroutine SELECT_COMMAND_LINE_VARIANT(STATUS)
    integer, intent(out) :: STATUS
    character(len=2) :: CODE, OPTION
    character(len=32) :: ARG
    integer :: I, LENGTH

    ! Validate the entire selection before binding or initializing anything.
    CODE = '  '
    do I = 1,command_argument_count()
       call get_command_argument(I,ARG,LENGTH)
       if (ARG == '--variant') then
          STATUS = FVS_UNKNOWN_VARIANT
          return
       end if
       if (index(ARG,'--variant=') /= 1) cycle
       OPTION = NORMALIZE_VARIANT(ARG(11:))
       if (LENGTH /= 12 .or. OPTION == '  ') then
          STATUS = FVS_UNKNOWN_VARIANT
          return
       end if
       if (CODE /= '  ' .and. CODE /= OPTION) then
          STATUS = FVS_VARIANT_CONFLICT
          return
       end if
       CODE = OPTION
    end do

    STATUS = FVS_NO_VARIANT
    if (CODE /= '  ') call FVS_SELECT_VARIANT(CODE,STATUS)
  end subroutine SELECT_COMMAND_LINE_VARIANT

  subroutine fvsSelectVariantC(TEXT,LENGTH,STATUS) bind(C, name='fvsSelectVariantC')
    use, intrinsic :: iso_c_binding, only: C_CHAR,C_INT
    character(kind=C_CHAR), intent(in) :: TEXT(*)
    integer(C_INT), intent(in) :: LENGTH
    integer(C_INT), intent(out) :: STATUS
    character(len=2) :: CODE
    integer :: RESULT

!DEC$ ATTRIBUTES DLLEXPORT :: fvsSelectVariantC

    if (LENGTH /= len(CODE)) then
       STATUS = FVS_UNKNOWN_VARIANT
       return
    end if
    CODE = TEXT(1)//TEXT(2)
    call FVS_SELECT_VARIANT(CODE,RESULT)
    STATUS = RESULT
  end subroutine fvsSelectVariantC

end module VARIANT_SELECTION_MOD
