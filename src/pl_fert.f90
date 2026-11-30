      subroutine pl_fert (ifrt, frt_kg, fertop)
      
!!    ~ ~ ~ PURPOSE ~ ~ ~
!!    this subroutine applies N and P specified by date and
!!    amount in the management file (.mgt)
!!    ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~

!!    ~ ~ ~ SUBROUTINES/FUNCTIONS CALLED ~ ~ ~
!!    SWAT: Erfc

!!    ~ ~ ~ ~ ~ ~ END SPECIFICATIONS ~ ~ ~ ~ ~ ~

      use mgt_operations_module
      use fertilizer_data_module
      use basin_module
      use organic_mineral_mass_module
      use hru_module, only : ihru, fertn, fertp, fertnh3, fertno3, fertorgn, fertorgp, fertp,  &
        fertsolp  

      implicit none 
      
      real :: rtof             !none          |weighting factor used to partition the 
                                          !              |organic N & P concentration of septic effluent
                                          !              |between the fresh organic and the stable organic pools
      integer :: j = 0                    !none          |hru counter
      integer :: l = 0                    !none          |layer counter 
      integer, intent (in) :: ifrt        !              |fertilizer type from fert data base
      integer, intent (in) :: fertop      !              |fertilizer operation type
      real, intent (in) :: frt_kg         !kg/ha         |total mass of fertilizer applied
      real :: fr_ly = 0.                  !fraction      |fraction of fertilizer applied to layer
      logical :: organic_flag

      organic_flag = .false.
      org_frt%n = 0.
      org_frt%p = 0.

      j = ihru
      
      rtof = man_coef%rtof
      !! flag an entry that carries organic N or P.  no c:n ratio is calculated
      !! any more - see the note below on why fertilizer.frt cannot supply one.
      if (bsn_cc%cswat == 2 ) then
        if (fertdb(ifrt)%forgn > 0. .or. fertdb(ifrt)%forgp > 0. ) then
          organic_flag = .true.
        endif
      endif
        
      if (organic_flag) then
        !    org_frt%c = forgn * frt_kg * 10.0    ! FG - removed because
                                                  ! fertilizer.frt is now only 
                                                  ! for synthetic fertilizer. 
                                                  ! No carbon should
                                                  ! be estimated
        org_frt%n = fertdb(ifrt)%forgn * frt_kg
        org_frt%p = fertdb(ifrt)%forgp * frt_kg
      endif
      
      !! add fertilizer to first and/or second layer
      do l = 1, 2
        if (l == 1) then
          fr_ly = chemapp_db(fertop)%surf_frac
        else
          fr_ly = 1. - chemapp_db(fertop)%surf_frac                     
        endif

        !! add mineral n and p for all methods
        soil1(j)%mn(l)%no3 = soil1(j)%mn(l)%no3 + fr_ly * frt_kg *          &
                       (1. - fertdb(ifrt)%fnh3n) * fertdb(ifrt)%fminn
        soil1(j)%mn(l)%nh4 = soil1(j)%mn(l)%nh4 + fr_ly * frt_kg *          &
                       fertdb(ifrt)%fnh3n * fertdb(ifrt)%fminn
        soil1(j)%mp(l)%lab = soil1(j)%mp(l)%lab + fr_ly * frt_kg *          & 
                       fertdb(ifrt)%fminp

        !! add total organic n and p for all methods
        soil1(j)%tot(l)%n = soil1(j)%tot(l)%n + rtof * fr_ly * frt_kg *     &
                       fertdb(ifrt)%forgn
        soil1(j)%tot(l)%p = soil1(j)%tot(l)%p + rtof * fr_ly * frt_kg *     &
                       fertdb(ifrt)%forgp

        ! for stable carbon - add n and p to active humus pool
        ! FG for cswat==0 branch only; the abg/blg split is not used here (no CENTURY lignin
        ! partitioning on this path)
        if (bsn_cc%cswat == 0) then
          soil1(j)%pl(1)%rsd(l)%abg%n = soil1(j)%pl(1)%rsd(l)%abg%n + rtof * fr_ly *            &
                       frt_kg * fertdb(ifrt)%forgn
          soil1(j)%pl(1)%rsd(l)%abg%p = soil1(j)%pl(1)%rsd(l)%abg%p + rtof * fr_ly * frt_kg *   &
                       fertdb(ifrt)%forgp
          soil1(j)%hact(l)%n = soil1(j)%hact(l)%n + (1. - rtof) * fr_ly *               &
                       frt_kg * fertdb(ifrt)%forgn
          ! FG - changed because hact should be added to previouse hact not the
          ! previous hsta added hact
          ! soil1(j)%hact(l)%p = soil1(j)%hsta(l)%p + (1. - rtof) * fr_ly * frt_kg *      &
          !             fertdb(ifrt)%forgp
          soil1(j)%hact(l)%p = soil1(j)%hact(l)%p + (1. - rtof) * fr_ly * frt_kg *      &
                       fertdb(ifrt)%forgp
        end if
        
        ! for SWAT-C put the organic N and P in the slow humus pool
        if ((bsn_cc%cswat == 2 ) .and. organic_flag) then
          
          ! FG all the n and p go into the respective slow pools.
          soil1(j)%hs(l)%n = soil1(j)%hs(l)%n + fr_ly * org_frt%n
          soil1(j)%hs(l)%p = soil1(j)%hs(l)%p + fr_ly * org_frt%p
          
        end if
        
      end do 

      !! summary calculations
      fertno3 = frt_kg * fertdb(ifrt)%fminn * (1. - fertdb(ifrt)%fnh3n)
      fertnh3 = frt_kg * (fertdb(ifrt)%fminn * fertdb(ifrt)%fnh3n)
      fertorgn = frt_kg * fertdb(ifrt)%forgn
      fertsolp = frt_kg * fertdb(ifrt)%fminp
      fertorgp = frt_kg * fertdb(ifrt)%forgp  
      fertn = fertn + frt_kg * (fertdb(ifrt)%fminn + fertdb(ifrt)%forgn)
      fertp = fertp + frt_kg * (fertdb(ifrt)%fminp + fertdb(ifrt)%forgp)
      
      return
      end subroutine pl_fert
