      subroutine basin_crop_output

!!    Purpose: Write daily and monthly basin harvest area and yield by crop.
!!    Called after HRU management each day. Reset the totals at the end of each reporting period.

      use basin_module, only : pco
      use plant_data_module, only : plts_bsn
      use plant_module, only : basin_plants, bsn_crop_yld_day, bsn_crop_yld_mon, bsn_crop_yld_z
      use time_module, only : time

      implicit none

      integer :: iplt
      real :: crop_yld_t_ha

      if (time%yrs > pco%nyskip) then
        !! daily print
        if (pco%crop_bsn%d == "y" .and. pco%day_print == "y" .and. pco%int_day_cur == pco%int_day) then
          do iplt = 1, basin_plants
            if (bsn_crop_yld_day(iplt)%area_ha <= 0.) cycle
            crop_yld_t_ha = bsn_crop_yld_day(iplt)%yield / bsn_crop_yld_day(iplt)%area_ha
            write (5103,100) time%day, time%mo, time%day_mo, time%yrc, iplt, plts_bsn(iplt), &
              bsn_crop_yld_day(iplt)%area_ha, bsn_crop_yld_day(iplt)%yield, crop_yld_t_ha
          end do
        end if

        !! monthly print, including a partial final month
        if (pco%crop_bsn%m == "y" .and. (time%end_mo == 1 .or. time%end_sim == 1)) then
          do iplt = 1, basin_plants
            if (bsn_crop_yld_mon(iplt)%area_ha <= 0.) cycle
            crop_yld_t_ha = bsn_crop_yld_mon(iplt)%yield / bsn_crop_yld_mon(iplt)%area_ha
            write (5102,101) time%mo, time%yrc, iplt, plts_bsn(iplt), bsn_crop_yld_mon(iplt)%area_ha, &
              bsn_crop_yld_mon(iplt)%yield, crop_yld_t_ha
          end do
        end if
      end if

      bsn_crop_yld_day = bsn_crop_yld_z
      if (time%end_mo == 1 .or. time%end_sim == 1) bsn_crop_yld_mon = bsn_crop_yld_z

100   format (4i8,i12,1x,a16,3f16.3)
101   format (2i8,i12,1x,a16,3f16.3)

      end subroutine basin_crop_output
