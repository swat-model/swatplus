      subroutine wallo_pou_deliv (ipou)
      
      use water_allocation_module
      use conditional_module
      use hydrograph_module
      use hru_module
      use time_module
      use sd_channel_module
      use plant_module
      use plant_data_module
      use constituent_mass_module
      use organic_mineral_mass_module
      use soil_module
      
      implicit none 

      integer, intent (in) :: ipou          !place of use number
      integer :: ipodu = 0                  !place of use daily duty number
      integer :: ipor = 0                   !point of receiving object number
      integer :: iob = 0                    !POD object number
      integer :: icha = 0                   !channel object number
      integer :: ird = 0                    !irrigation district number
      integer :: j = 0                      !hru number for irrigation
      integer :: jj = 0                     !
      integer :: id = 0                     !decision table id
      integer :: irdb = 0                   !irrigation farm/district number
      real :: water_avail = 0.      !m3     |water still available for irrigating each hru
      real :: deliv = 0.            !m3     |total water delivered to irrigation use
      real :: rto = 0.              !ratio  |ratio of delivered vs amount in delivery object
    
      !! iob is the POU number to deliver - irr delivers to all hrus with a demand
      iob = pou(ipou)%typ_num
          select case (pou(ipou)%typ)
            !! case ("irr") is set in wallo_withdraw - irrig(j)%applied, irrig(j)%runoff, and irrig(ihru)%water
            case ("irr")
              !! set max rate for the day - convert to m3/s
              poud_met(ipou)%duty_tot%duty = pou(ipou)%demand
              poud_met(ipou)%duty_tot%deliv = deliv
                
            !! divert flow into the channel in sd_channel_control3
            case ("cha")
              icha = sd_ch(iob)%obj_no
              ob(icha)%trans = ob(icha)%trans + poud_om(ipou)%pods
            
            case ("res")
              !! reservoir transfer - maintain reservoir levels at a specified level or required transfer
                res(iob) = res(iob) + poud_om(ipou)%pods
            
            case ("aqu")
              !! aquifer transfer - maintain aquifer levels at a specified level or required transfer
              aqu(iob) = aqu(iob) + poud_om(ipou)%pods
              !! calculate water table depth
              
            case ("wtp")
              if (pou(ipou)%pods > 0) then
                !! wastewater treatment 
                wtp_om_stor(iob) = wtp_om_stor(iob) + poud_om(ipou)%pods
                !! compute outflow and concentrations
                call wallo_treatment (ipou)
              end if
              
            case ("use")
              if (pou(ipou)%pods > 0) then
                !! water use (domestic, industrial, commercial) 
                wuse_om_stor(iob) = wuse_om_stor(iob) + poud_om(ipou)%pods
                !! compute outflow and concentrations
                call wallo_use (ipou)
              end if
              
            case ("wtow")
              !! water tower storage - doesn't change concentrations or compute outflow
              wtow_om_stor(iob) = wtow_om_stor(iob) + poud_om(ipou)%pods
           
            case ("can")
              !! canal storage - compute outflow - change concentrations?
              canal_om_stor(iob) = canal_om_stor(iob) + poud_om(ipou)%pods
              !! compute losses - evap and seepage, and outflow
              call wallo_canal (iob)
              
            case ("orcv")
              !! outside receiving object
              orcv_om(iob) = orcv_om(iob) + poud_om(ipou)%pods
           
            end select
            
      return
      end subroutine wallo_pou_deliv
