!=====================!
!   econ : ecstatus   !
!=====================!
! ECON $Id$
! AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT,
! UT, WC, WS implementation of ECSTATUS, GETISPRETENDACTIVE (SP08 + MOD14),
! renamed ECSTATUS_ECON, GETISPRETENDACTIVE_ECON. Each of these variants'
! BINDIMPL routine binds them to the dispatcher in dispatch/execon.f90 when
! the program is loaded; callers use the dispatcher. The bodies are unchanged.
! SETPRETENDSTATUS keeps its name: econ/ecstatus.f90 keeps the legacy external
! procedure.
module ECSTATUS_ECON_MOD
  implicit none
  private
  public :: ECSTATUS_ECON, GETISPRETENDACTIVE_ECON, SETPRETENDSTATUS

contains

  subroutine ECSTATUS_ECON(ICYC, NCYC, IY, beforeCuts)
    use OPFIND_MOD, only: OPFIND, OPGET, OPDONE

    ! Author Fred Martin, WA DNR,
    ! Determines ECON and PRETEND status each cycle.
    !  Pretend mode is "on" only if active in the first year of a cycle.

    ! Called after each call to EVMON in GRINC to obtain activities (econStart and pretend) triggered by events during a cycle

    ! 10/12/2012 Removed saved variables & created new commons

    ! Variables from FVS
    !   beforeCuts - 0 = ECSTATUS being called before CUTS, 1 = ECSTATUS being called after CUTS
    !   ICYC       - current cycle number.
    !   NCYC       - number of cycles in simulation.
    !   IDT        - eventYear, year an Event Monitor activity is scheduled to take place.
    !   IY         - array of actual simulation years, 1=inventory year, 2=end 1st cycle, 3=end 2nd cycle, etc.

    use ECNCOM_MOD, only: PRETEND_ACTIVITY, ECON_START_YEAR, ECONSTARTYEAR, DOSEV, ISECONTOBE, &
         &DISCOUNTRATE, SEVINPUT
    use ECNCOMSAVES_MOD, only: ISPRETENDACTIVE, PRETENDSTARTYEAR, PRETENDENDYEAR
    implicit none

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    integer               :: evntCnt,i,IACTK,IDT,parmsCnt
    integer,dimension(1) :: pretend = (/PRETEND_ACTIVITY/),econStart = (/ECON_START_YEAR/)
    integer,intent(in)   :: beforeCuts,ICYC,NCYC
    integer,intent(in),dimension(NCYC) :: IY

    logical,intent(out) :: isPretend

    real,dimension(1)       :: pretendDuration(1)
    real,dimension(3)       :: strtParms(3)

    if (.not.isEconToBe) return

    !    Determine 1st econStartYear to ensure PRETEND is not activated before ECON starts
    if (econStartYear > IY(ICYC)) then !Intial econStartYear = 9999
       call OPFIND (1, econStart, evntCnt) !1=#event types, activity type, returns evntCnt=#found events
       if (evntCnt > 0) then
          do i = 1, evntCnt !Get last ECON start specs for a given cycle
             !Entry in OPFIND, 1=event #, 2=parms dimension, returns IDT, IACTK, parmsCnt, & parms
             call OPGET (i, 3, IDT, IACTK, parmsCnt, strtParms)
             call OPDONE(i, IDT) !Entry in OPFIND, i=event id, IDT=date accomplished
          end do
          econStartYear = IDT
          pretendStartYear = econStartYear
          discountRate = strtParms(1)
          sevInput = strtParms(2)
          doSev = .false.
          if (strtParms(3) > 0.0) doSev = .true.
       end if
    end if

    !    Capture all PRETEND activites to preserve even before ECON starts
    call OPFIND(1, pretend, evntCnt) !1=array size of pretend actions, returns evntCnt for this cycle
    do i = 1, evntCnt
       !Entry in OPFIND, i=event #, 1=parms dimension, returns IDT, IACTK, parmsCnt, & parms
       call OPGET(i, 1, IDT, IACTK, parmsCnt, pretendDuration)
       if (IACTK == PRETEND_ACTIVITY) then
          if (IDT + beforeCuts > pretendEndYear)&
               &pretendStartYear = IDT + beforeCuts !Ensure continuation of PRETEND status across multiple keywords
          pretendEndYear = NINT(pretendDuration(1)) + IDT+beforeCuts-1 !Duration uses last activity
          call OPDONE (i, IDT + beforeCuts)
       end if
    end do

    if (beforeCuts == 0) then !isPretendActive set prior to cuts.f for entire cycle
       if (pretendStartYear >= econStartYear) then !Ensure pretend is not activated prior to start of ECON
          if (pretendStartYear <= IY(ICYC) .and.&
               &pretendEndYear >= IY(ICYC)) then !Only set pretend activitiy if econ active in 1st year of a cycle
             isPretendActive = .true.
          else
             isPretendActive = .false.
          end if
       end if
    end if

    return

    entry GETISPRETENDACTIVE_ECON(isPretend)
    isPretend = isPretendActive
    return

    !    Set "saved/common" variables to an intial state before each simulation
    !    Called in ecininit.f
    entry setPretendStatus()
    isPretendActive = .false.
    pretendStartYear = 0
    pretendEndYear = 0
    return

  end subroutine ECSTATUS_ECON

end module ECSTATUS_ECON_MOD
