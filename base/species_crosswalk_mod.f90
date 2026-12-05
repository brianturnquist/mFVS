!=======================================================!
!   Map native species indices to a component's donor
!=======================================================!
module SPECIES_CROSSWALK_MOD
  use NATIVE_SPECIES_MOD, only: SPECIES_CATALOG, GET_SPECIES_CATALOG
  use VARCFG_MOD, only: NORMALIZE_VARIANT
  use SPCTRN_VIE_MOD, only: GET_VIE_SURROGATE_RULES
  use SPCTRN_VLS_MOD, only: GET_VLS_SURROGATE_RULES
  use SPCTRN_BC_MOD, only: BC_SPECIES_ALIAS
  use UPCASE_MOD, only: UPCASE
  implicit none
  private

  type, public :: SPECIES_MAPPING
    integer :: DONOR_INDEX = 0
    character(len=14) :: METHOD = 'unmapped'
  end type SPECIES_MAPPING

  public :: BUILD_SPECIES_CROSSWALK, APPLY_NAMED_SURROGATE, PARSE_SPECIES_SURROGATE

contains

  logical function PARSE_SPECIES_SURROGATE(TEXT,ROW,NAME) result(FOUND)
    character(len=*), intent(in) :: TEXT
    integer, intent(out) :: ROW
    character(len=*), intent(out) :: NAME
    integer :: COLON,IOS,I

    FOUND = .false.
    COLON = index(TEXT,':')
    if (COLON <= 1 .or. COLON >= len_trim(TEXT)) return
    if (verify(TEXT(:COLON-1),'0123456789') /= 0) return
    if (len_trim(TEXT(COLON+1:)) > len(NAME)) return
    read(TEXT(:COLON-1),*,iostat=IOS) ROW
    if (IOS /= 0) return

    NAME = TEXT(COLON+1:)
    do I = 1,len_trim(NAME)
       call UPCASE(NAME(I:I))
    end do
    FOUND = .true.
  end function PARSE_SPECIES_SURROGATE

  pure subroutine BUILD_SPECIES_CROSSWALK(BASE,DONOR,CROSSWALK)
    character(len=*), intent(in) :: BASE,DONOR
    type(SPECIES_MAPPING), allocatable, intent(out) :: CROSSWALK(:)
    type(SPECIES_CATALOG) :: SOURCE,TARGET
    character(len=2) :: BASE_CODE,DONOR_CODE
    character(len=8), allocatable :: RULES(:,:)
    integer :: I

    BASE_CODE = NORMALIZE_VARIANT(BASE)
    DONOR_CODE = NORMALIZE_VARIANT(DONOR)
    SOURCE = GET_SPECIES_CATALOG(BASE_CODE)
    TARGET = GET_SPECIES_CATALOG(DONOR_CODE)
    ! An unallocated result signals that one of the variant codes is invalid.
    if (.not.allocated(SOURCE%ALPHA) .or. .not.allocated(TARGET%ALPHA)) return
    allocate(CROSSWALK(size(SOURCE%ALPHA)))

    if (BASE_CODE == DONOR_CODE) then
       do I = 1,size(CROSSWALK)
          CROSSWALK(I) = SPECIES_MAPPING(I,'identity')
       end do
       return
    end if

    ! SOFT and HARD are BC model groups. Their FIA values also identify
    ! real taxa, so those values cannot establish taxonomic identity.
    if (BASE_CODE == 'BC') then
       where (SOURCE%PLANTS == 'SOFT' .or. SOURCE%PLANTS == 'HARD') SOURCE%FIA = ' '
    end if
    if (DONOR_CODE == 'BC') then
       where (TARGET%PLANTS == 'SOFT' .or. TARGET%PLANTS == 'HARD') TARGET%FIA = ' '
    end if

    call GET_VIE_SURROGATE_RULES(DONOR_CODE,RULES)
    if (.not.allocated(RULES)) call GET_VLS_SURROGATE_RULES(DONOR_CODE,RULES)
    do I = 1,size(CROSSWALK)
       if (SOURCE%ALPHA(I) == ' ' .and. SOURCE%FIA(I) == ' ' .and. SOURCE%PLANTS(I) == ' ') then
          CROSSWALK(I)%METHOD = 'unused'
          cycle
       end if
       call FIND_NATIVE_MATCH(SOURCE%FIA(I),SOURCE%PLANTS(I),TARGET,CROSSWALK(I))
       if (CROSSWALK(I)%METHOD /= 'unmapped') cycle
       if (allocated(RULES)) call FIND_DONOR_SURROGATE(SOURCE%FIA(I),SOURCE%PLANTS(I),TARGET,RULES,CROSSWALK(I))
    end do
  end subroutine BUILD_SPECIES_CROSSWALK

  pure subroutine FIND_NATIVE_MATCH(FIA,PLANTS,TARGET,MATCH)
    character(len=*), intent(in) :: FIA,PLANTS
    type(SPECIES_CATALOG), intent(in) :: TARGET
    type(SPECIES_MAPPING), intent(out) :: MATCH
    logical :: FIA_MATCH(size(TARGET%FIA)), PLANT_MATCH(size(TARGET%PLANTS))
    logical :: CANDIDATES(size(TARGET%FIA))
    integer :: I

    ! Compare identifiers only within their own namespaces. A single code
    ! can establish a match when the other identifier is absent on either
    ! side. Two present identifiers must agree on the native donor row.
    FIA_MATCH = FIA /= ' ' .and. TARGET%FIA == FIA
    PLANT_MATCH = PLANTS /= ' ' .and. TARGET%PLANTS == PLANTS
    if (any(FIA_MATCH .and. PLANT_MATCH)) then
       CANDIDATES = FIA_MATCH .and. PLANT_MATCH
       MATCH%METHOD = 'fia+plants'
    else if (any(FIA_MATCH) .and. any(PLANT_MATCH)) then
       MATCH%METHOD = 'conflict'
       return
    else if (any(FIA_MATCH)) then
       CANDIDATES = FIA_MATCH
       MATCH%METHOD = 'fia'
    else if (any(PLANT_MATCH)) then
       CANDIDATES = PLANT_MATCH
       MATCH%METHOD = 'plants'
    else
       return
    end if

    if (count(CANDIDATES) /= 1) then
       MATCH%METHOD = 'ambiguous'
       return
    end if
    I = findloc(CANDIDATES,.true.,dim=1)
    if ((FIA /= ' ' .and. TARGET%FIA(I) /= ' ' .and. TARGET%FIA(I) /= FIA) .or. &
         &(PLANTS /= ' ' .and. TARGET%PLANTS(I) /= ' ' .and. TARGET%PLANTS(I) /= PLANTS)) then
       MATCH%METHOD = 'conflict'
       return
    end if
    MATCH%DONOR_INDEX = I
  end subroutine FIND_NATIVE_MATCH

  pure subroutine FIND_DONOR_SURROGATE(FIA,PLANTS,TARGET,RULES,MATCH)
    character(len=*), intent(in) :: FIA,PLANTS,RULES(:,:)
    type(SPECIES_CATALOG), intent(in) :: TARGET
    type(SPECIES_MAPPING), intent(out) :: MATCH
    logical :: FIA_MATCH(size(RULES,1)), PLANT_MATCH(size(RULES,1)), ROWS(size(RULES,1))
    character(len=8) :: ALPHA
    integer :: FIRST

    FIA_MATCH = FIA /= ' ' .and. RULES(:,1) == FIA
    PLANT_MATCH = PLANTS /= ' ' .and. RULES(:,2) == PLANTS
    ROWS = FIA_MATCH .or. PLANT_MATCH
    if (.not.any(ROWS)) return

    ! A row recording both identifiers takes precedence over rows naming
    ! only one. Otherwise every matched rule must name the same target.
    if (any(FIA_MATCH .and. PLANT_MATCH)) ROWS = FIA_MATCH .and. PLANT_MATCH
    FIRST = findloc(ROWS,.true.,dim=1)
    ALPHA = RULES(FIRST,3)
    if (any(ROWS .and. RULES(:,3) /= ALPHA)) then
       MATCH%METHOD = 'ambiguous'
       return
    end if
    if (ALPHA == ' ' .or. ALPHA == 'XX') return
    if (count(TARGET%ALPHA == ALPHA) > 1) then
       MATCH%METHOD = 'ambiguous'
       return
    end if

    ! Some legacy translation targets are missing from the native table.
    ! An absent target leaves an unresolved row for the caller to handle.
    MATCH%DONOR_INDEX = findloc(TARGET%ALPHA,ALPHA,dim=1)
    if (MATCH%DONOR_INDEX == 0) return
    if (any(FIA_MATCH) .and. any(PLANT_MATCH)) then
       MATCH%METHOD = 'donor-both'
    else if (any(FIA_MATCH)) then
       MATCH%METHOD = 'donor-fia'
    else
       MATCH%METHOD = 'donor-plants'
    end if
  end subroutine FIND_DONOR_SURROGATE

  pure subroutine APPLY_NAMED_SURROGATE(DONOR,NAME,MATCH,FOUND)
    character(len=*), intent(in) :: DONOR,NAME
    type(SPECIES_MAPPING), intent(inout) :: MATCH
    logical, intent(out) :: FOUND
    type(SPECIES_CATALOG) :: TARGET
    character(len=2) :: DONOR_CODE,ALIAS
    integer :: I,IOS

    FOUND = .false.
    if (MATCH%DONOR_INDEX /= 0 .or. MATCH%METHOD == 'unused' .or. len_trim(NAME) == 0) return
    DONOR_CODE = NORMALIZE_VARIANT(DONOR)
    TARGET = GET_SPECIES_CATALOG(DONOR_CODE)
    if (.not.allocated(TARGET%ALPHA)) return

    if (NAME(1:1) == '#') then
       ! Use the donor index when its alpha name refers to several rows.
       if (len_trim(NAME) < 2 .or. verify(trim(NAME(2:)),'0123456789') /= 0) return
       read(NAME(2:),*,iostat=IOS) I
       if (IOS /= 0) return
    else
       if (count(TARGET%ALPHA == NAME) > 1) return
       I = findloc(TARGET%ALPHA,NAME,dim=1)
       if (I == 0 .and. DONOR_CODE == 'BC' .and. len_trim(NAME) <= len(ALIAS)) then
          ALIAS = NAME
          I = BC_SPECIES_ALIAS(ALIAS)
       end if
    end if
    if (I < 1 .or. I > size(TARGET%ALPHA)) return
    if (TARGET%ALPHA(I) == ' ' .and. TARGET%FIA(I) == ' ' .and. TARGET%PLANTS(I) == ' ') return

    MATCH = SPECIES_MAPPING(I,'explicit')
    FOUND = .true.
  end subroutine APPLY_NAMED_SURROGATE

end module SPECIES_CROSSWALK_MOD
