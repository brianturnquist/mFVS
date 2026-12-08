!===================!
!   econ : ecsetp   !
!===================!
! ECON $Id$
! AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT,
! UT, WC, WS implementation of ECSETP (SP08 + MOD14), renamed ECSETP_ECON. Each
! of these variants' BINDIMPL routine binds it to the dispatcher in
! dispatch/execon_mod.f90 when the program is loaded; callers use the
! dispatcher. The bodies are unchanged.
module ECSETP_ECON_MOD
  implicit none
  private
  public :: ECSETP_ECON

contains

  subroutine ECSETP_ECON(IY)
    use RDPSRT_MOD, only: RDPSRT

    ! Author Fred Martin, WA DNR,

    ! Initialize ECON start if necessary and creates sorted indexes for accumulating harvest revenues from keywords.

    ! Called from MAIN in cycle=0, once for each simulated stand after reading all keywords.

    ! Variables from FVS
    !  IY     - array of actual simulation years, 1=inventory year, 2=end 1st cycle, 3=end 2nd cycle, etc.
    !  KODE   - return code, where: 0 implies no errors, 1 implies the referenced activity could not be found.
    !  MAXSP  - maximum number of species codes used by a specific variant, from PRGPRM.F77.

    use VARCFG_MOD, only: CFG_MAXSP
    use OPNEW_MOD, only: OPNEW
    use ECNCOM_MOD, only: MAX_REV_UNITS, ECON_START_YEAR, ECONSTARTYEAR, HRVREVCNT, &
         &HRVREVDIAINDX, ISECONTOBE, HRVREVDIA
    implicit none

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    integer             :: i,j,KODE
    integer,intent(in) :: IY(*)

    real,dimension(3)  :: parms = 0.0 !1=maximum number of Event Monitor parms

    if (.not.isEconToBe) then
       econStartYear = 9999
       return
    end if

    !    Check for absence of STRTECON keywords and if none submitted, set econStartYear to beginning of FVS
    if (econStartYear == -9999) then !No valid STRTECON keyword read
       call OPNEW(KODE, IY(1), ECON_START_YEAR, 3, parms)
       econStartYear = 9999
    end if

    !    Load sorted indexes to harvest revenue array values, in descending order of DIB or DBH
    do i = 1, CFG_MAXSP
       do j = 1, MAX_REV_UNITS
          if (hrvRevCnt(i,j) > 0) then
             !**               hrvRevDiaIndx(i,j,:) = hrvRevDia(i,j,:)  DON'T SEE NEED FOR THIS   !Case if hrvRevCnt(i,j)=1
             call RDPSRT(hrvRevCnt(i,j), hrvRevDia(i,j,:),&
                  &hrvRevDiaIndx(i,j,:), .true.)
          end if
       end do
    end do

    return
  end subroutine ECSETP_ECON

end module ECSETP_ECON_MOD
