!====================================================!
!   Inspect a species crosswalk from the command line
!====================================================!
module SPECIES_CROSSWALK_REPORT_MOD
  use, intrinsic :: iso_fortran_env, only: error_unit, output_unit
  use NATIVE_SPECIES_MOD, only: SPECIES_CATALOG, GET_SPECIES_CATALOG
  use SPECIES_CROSSWALK_MOD, only: SPECIES_MAPPING, BUILD_SPECIES_CROSSWALK, APPLY_NAMED_SURROGATE
  use VARCFG_MOD, only: NORMALIZE_VARIANT
  use UPCASE_MOD, only: UPCASE
  implicit none
  private
  character(len=*), parameter, public :: CROSSWALK_OPTION = '--species-crosswalk'
  public :: REPORT_SPECIES_CROSSWALK

contains

  subroutine REPORT_SPECIES_CROSSWALK(STATUS)
    integer, intent(out) :: STATUS
    character(len=64) :: ARG
    character(len=2) :: BASE,DONOR
    type(SPECIES_CATALOG) :: SOURCE,TARGET
    type(SPECIES_MAPPING), allocatable :: CROSSWALK(:)
    integer, parameter :: FIRST = len(CROSSWALK_OPTION)+2
    integer :: I,J,IOS,LENGTH

    STATUS = 1
    call get_command_argument(1,ARG,LENGTH,IOS)
    if (IOS /= 0 .or. LENGTH /= FIRST+4 .or. ARG(FIRST+2:FIRST+2) /= ',') then
       write(error_unit,'(A)') 'FVS requires --species-crosswalk=BASE,DONOR.'
       return
    end if
    BASE = NORMALIZE_VARIANT(ARG(FIRST:FIRST+1))
    DONOR = NORMALIZE_VARIANT(ARG(FIRST+3:FIRST+4))
    call BUILD_SPECIES_CROSSWALK(BASE,DONOR,CROSSWALK)
    if (.not.allocated(CROSSWALK)) then
       write(error_unit,'(A)') 'FVS species crosswalk requires two known variants.'
       return
    end if

    ! Validate every selection before printing so an invalid choice cannot
    ! leave a partial table on stdout. This query never selects a run variant.
    do I = 2,command_argument_count()
       call get_command_argument(I,ARG,status=IOS)
       if (IOS == 0) then
          if (READ_NAMED_SURROGATE(ARG,DONOR,CROSSWALK)) cycle
       end if
       write(error_unit,'(A)') 'Invalid species crosswalk argument '//trim(ARG)// &
            &'. Use --surrogate=BASE_INDEX:DONOR_CODE or --surrogate=BASE_INDEX:#DONOR_INDEX for an unresolved row.'
       return
    end do

    SOURCE = GET_SPECIES_CATALOG(BASE)
    TARGET = GET_SPECIES_CATALOG(DONOR)
    write(output_unit,'(A)') 'base,base_index,base_fvs,base_fia,base_plants,'// &
         &'donor,donor_index,donor_fvs,donor_fia,donor_plants,method'
    do I = 1,size(CROSSWALK)
       J = CROSSWALK(I)%DONOR_INDEX
       write(output_unit,'(*(g0))',advance='no') BASE,',',I,',',trim(SOURCE%ALPHA(I)),',', &
            &trim(SOURCE%FIA(I)),',',trim(SOURCE%PLANTS(I)),',',DONOR,',',J,','
       if (J /= 0) then
          write(output_unit,'(*(g0))') trim(TARGET%ALPHA(J)),',',trim(TARGET%FIA(J)),',', &
               &trim(TARGET%PLANTS(J)),',',trim(CROSSWALK(I)%METHOD)
       else
          write(output_unit,'(A)') ',,,'//trim(CROSSWALK(I)%METHOD)
       end if
    end do
    STATUS = 0
  end subroutine REPORT_SPECIES_CROSSWALK

  logical function READ_NAMED_SURROGATE(ARG,DONOR,CROSSWALK) result(FOUND)
    character(len=*), intent(in) :: ARG,DONOR
    type(SPECIES_MAPPING), intent(inout) :: CROSSWALK(:)
    character(len=*), parameter :: OPTION = '--surrogate='
    integer, parameter :: FIRST = len(OPTION)+1
    integer :: COLON,I,ROW,IOS
    character(len=len(ARG)) :: NAME

    FOUND = .false.
    if (index(ARG,OPTION) /= 1) return
    COLON = index(ARG,':')
    if (COLON <= FIRST .or. COLON >= len_trim(ARG)) return
    if (verify(ARG(FIRST:COLON-1),'0123456789') /= 0) return
    read(ARG(FIRST:COLON-1),*,iostat=IOS) ROW
    if (IOS /= 0) return
    if (ROW < 1 .or. ROW > size(CROSSWALK)) return

    NAME = ARG(COLON+1:)
    do I = 1,len_trim(NAME)
       call UPCASE(NAME(I:I))
    end do
    call APPLY_NAMED_SURROGATE(DONOR,NAME,CROSSWALK(ROW),FOUND)
  end function READ_NAMED_SURROGATE

end module SPECIES_CROSSWALK_REPORT_MOD
