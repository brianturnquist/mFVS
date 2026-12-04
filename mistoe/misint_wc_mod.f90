!=======================!
!   mistoe : misintwc   !
!=======================!
! MISTOE $Id$
! WC implementation of MISINT (SP08 + MOD14), renamed MISINT_WC. The WC
! BINDIMPL routine binds it to the dispatcher in dispatch/exmist_mod.f90 when
! the program is loaded; callers use the dispatcher. The bodies are unchanged.
module MISINT_WC_MOD
  use NATIVE_EXTENTS_MOD, only: MAXSP_TABLE => MAXSP_WC
  implicit none
  private
  public :: MISINT_WC

contains

  subroutine MISINT_WC

    !  Purpose:
    !     Mistletoe parameter initialization routine. This routine is
    !  variant dependent and sets the variant dependent variables for other
    !  mistletoe routines. This is the Western Cascades version.

    !  Call list definitions:

    !  Local variable definitions:
    !     DEBUG:  Logical flag to turn debug on and off.
    !     AFIT:   Array of MISFIT data.
    !     ACSP:   Array of CSPARR data.
    !     ADGP:   Array of DGPMDR data.
    !     APMC:   Array of PMCSP data.

    !  Common block variables and parameters:
    !     CSPARR: From MISCOM; 2-char. representations of all species.
    !     DGPDMR: From MISCOM; diameter growth potentials based on species
    !                and DMR (0-6).
    !     ICYC:   From CONTRL; cycle index number.
    !     JOSTND: From CONTRL; logical unit number for stand output.
    !     MISFIT: From MISCOM; tells which species are affected by DM.
    !     PMCSP:  From MISCOM; percent mortality coefficients by species.

    !  Revision History :
    !     03/01/95 - Lance R. David (MAG)
    !       Exception values for growth modification replaced by
    !       values described in the Interim Dwarf Mistletoe Impact
    !       Modeling System Users Guide and Reference Manual.
    !     06/25/96 - Julie C. Williams-Cipriani (FHTET-FC)
    !       Added SF, WF, GF, NF, WP, PP, and KP to the list of
    !       species affected my mistletoe in the WC variant; using
    !       default mortality & diameter growth values from the UG.
    !     19-OCT-2005 Lance R. David (FHTET)
    !       Corrected specie codes to match specie codes in FVS.
    !     21-APR-2009 Lance R. David (FMSC)
    !       Change species code CO to CW (Black Cottonwood),
    !       J to WJ (Western Juniper), BC to CH (Bitter Cherry).
    !  12-JUL-2011 Lance R. David (FMSC)
    !    Added arrays for height growth impacts.
    !    Impact values must be supplied by MistHMod keyword.

    use VARCFG_MOD, only: CFG_MAXSP
    use DBCHK_MOD, only: DBCHK
    use MISCOM_MOD, only: CSPARR, MISFIT, DGPDMR, HGPDMR, PMCSP
    use CONTRL_MOD, only: ICYC, JOSTND
    implicit none

    !.... Parameter statements.

    !.... Parameter include files.

    ! Common blocks
    include 'PRGPRM.f90'

    !.... Common include files.


    !.... Variable declarations.

    ! Variables
    logical :: DEBUG
    real    :: ADGP(MAXSP,7),AHGP(MAXSP,7),APMC(MAXSP,3)
    character(len=2) :: ACSP(MAXSP)
    integer :: I,J,AFIT(MAXSP)

    !.... Data statements.

    !.... Species character representations

    data (ACSP(I),I = 1,MAXSP_TABLE)&
         &/'SF','WF','GF','AF','RF','**','NF','YC','IC','ES',&
         &'LP','JP','SP','WP','PP','DF','RW','RC','WH','MH',&
         &'BM','RA','WA','PB','GC','AS','CW','WO','WJ','LL',&
         &'WB','KP','PY','DG','HT','CH','WI','**','OT'/

    !.... Species affected by mistletoe

    data (AFIT(I),I = 1,MAXSP_TABLE)&
         &/  1,   1,   1,   1,   1,   0,   1,   0,   0,   0,&
         &1,   0,   0,   1,   1,   1,   0,   0,   1,   1,&
         &0,   0,   0,   0,   0,   0,   0,   0,   0,   0,&
         &0,   1,   0,   0,   0,   0,   0,   0,   0/

    !.... Diameter growth rates
    !.... 03/01/95 - Lance R. David (MAG)
    !....    Exception values replaced by values described in
    !....    Interim Dwarf Mistletoe Impact Modeling System
    !....    Users Guide and Reference Manual, February, 1993
    !....    Pages 20-28 for species AF, RF, LP, DF, WH and MH.
    !....    The original values found on page 31 were:
    !    &   1.0, 1.0, 1.0, .92, .92, .92, .92,
    !    &   1.0, 1.0, .92, .92, .92, .92, .92,
    !    &   1.0, .96, .96, .96, .96, .96, .96,
    !    &   1.0, 1.0, 1.0, .89, .89, .74, .74,
    !    &   1.0, .97, .97, .90, .90, .83, .83,
    !    &   1.0, 1.0, 1.0, .97, .97, .96, .96,

    data ((ADGP(I,J),J = 1,7),I = 1,MAXSP_TABLE)&
         &/1.0, 1.0, 1.0, .98, .95, .70, .50,&
         &1.0, 1.0, 1.0, .98, .95, .70, .50,&
         &1.0, 1.0, 1.0, .98, .95, .70, .50,&
         &1.0, 1.0, 1.0, .98, .95, .70, .50,&
         &1.0, 1.0, 1.0, .98, .95, .70, .50,&
         &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,&
         &1.0, 1.0, 1.0, .98, .95, .70, .50,&
         &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,&
         &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,&
         &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,&
         &1.0, 1.0, 1.0, 1.0, .94, .80, .59,&
         &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,&
         &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,&
         &1.0, 1.0, 1.0, 1.0, .94, .80, .59,&
         &1.0, 1.0, 1.0, .98, .86, .73, .50,&
         &1.0, .98, .97, .85, .80, .52, .44,&
         &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,&
         &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,&
         &1.0, 1.0, 1.0, 1.0, .94, .80, .59,&
         &1.0, 1.0, 1.0, .98, .86, .73, .50,&
         &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,&
         &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,&
         &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,&
         &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,&
         &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,&
         &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,&
         &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,&
         &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,&
         &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,&
         &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,&
         &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,&
         &1.0, 1.0, 1.0, 1.0, .94, .80, .59,&
         &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,&
         &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,&
         &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,&
         &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,&
         &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,&
         &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,&
         &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0/

    !.... Height growth potential rates
    !....
    !.... Using Douglas-fir height growth impact values described in:
    !....
    !.... Marshall, Katy 2007. Permanent plots for measuring spread and
    !.... impact of Douglas-fir dwarf mistletoe in the Southern Oregon
    !.... Cascades, Pacific Northwest Region: Results of the ten year
    !.... remeasurement. USDA Forest Service, Pacific Northwest Region,
    !.... Southwest Oregon Forest Insect and Disease Service Center,
    !.... Central Point, Oregon. SWOFIDSC-07-04. 34 pp.
    !....
    !.... Default values for DF in this table would be:
    !.... &   1.0,1.0,1.0,.95,.65,.50,.10,
    !.... So that impacts are not unknowingly applied to projections,
    !.... the values must be supplied with the MistHMod keyword.
    !.... when appropriat default values are developed, they will be
    !.... set here.

    data ((AHGP(I,J),J = 1,7),I = 1,MAXSP_TABLE)&
         &/1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
         &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
         &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
         &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
         &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
         &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
         &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
         &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
         &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
         &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
         &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
         &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
         &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
         &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
         &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
         &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
         &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
         &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
         &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
         &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
         &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
         &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
         &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
         &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
         &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
         &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
         &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
         &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
         &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
         &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
         &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
         &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
         &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
         &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
         &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
         &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
         &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
         &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
         &1.0,1.0,1.0,1.0,1.0,1.0,1.0/

    !.... Mortality coefficients

    data ((APMC(I,J),J = 1,3),I = 1,MAXSP_TABLE)&
         &/0.0,  0.00159,  0.00508,&
         &0.0,  0.00159,  0.00508,&
         &0.0,  0.00159,  0.00508,&
         &0.0,  0.00159,  0.00508,&
         &0.0,  0.00159,  0.00508,&
         &0.0,  0.0,  0.0,&
         &0.0,  0.00159,  0.00508,&
         &0.0,  0.0,  0.0,&
         &0.0,  0.0,  0.0,&
         &0.0,  0.0,  0.0,&
         &0.00112,  0.02170,  -0.00171,&
         &0.0,  0.0,  0.0,&
         &0.0,  0.0,  0.0,&
         &0.00112,  0.02170,  -0.00171,&
         &0.00681,  -0.00580,  0.00935,&
         &0.01319,  -0.01627,  0.00822,&
         &0.0,  0.0,  0.0,&
         &0.0,  0.0,  0.0,&
         &0.00681,  -0.00580,  0.00935,&
         &0.00681,  -0.00580,  0.00935,&
         &0.0,  0.0,  0.0,&
         &0.0,  0.0,  0.0,&
         &0.0,  0.0,  0.0,&
         &0.0,  0.0,  0.0,&
         &0.0,  0.0,  0.0,&
         &0.0,  0.0,  0.0,&
         &0.0,  0.0,  0.0,&
         &0.0,  0.0,  0.0,&
         &0.0,  0.0,  0.0,&
         &0.0,  0.0,  0.0,&
         &0.0,  0.0,  0.0,&
         &0.00112,  0.02170,  -0.00171,&
         &0.0,  0.0,  0.0,&
         &0.0,  0.0,  0.0,&
         &0.0,  0.0,  0.0,&
         &0.0,  0.0,  0.0,&
         &0.0,  0.0,  0.0,&
         &0.0,  0.0,  0.0,&
         &0.0,  0.0,  0.0/

    !.... Check for debug.

    call DBCHK(DEBUG,'MISINT',6,ICYC)

    if (DEBUG) write(JOSTND,10)ICYC
    10 format(' Begin/end MISINTWC: Cycle = ',I5)

    !.... Mistletoe model initializations.

    do I = 1,CFG_MAXSP
       MISFIT(I) = AFIT(I)
       CSPARR(I) = ACSP(I)
       do J = 1,7
          DGPDMR(I,J) = ADGP(I,J)
          HGPDMR(I,J) = AHGP(I,J)
          100 continue
       end do
       do J = 1,3
          PMCSP(I,J) = APMC(I,J)
          150 continue
       end do
       200 continue
    end do

    return
  end subroutine MISINT_WC

end module MISINT_WC_MOD
