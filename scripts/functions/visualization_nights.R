#' Plot Nightly Sleep Signals for a Participant with Algorithms' Outputs
#'
#' Visualizes acceleration, angles, invalid periods, and sleep period time window results
#' (SPT-window and guiders) for a single participant across wrist and hip devices.
#' This function plots time series and annotations for wrist (reference),
#' and two algorithms applied to hip data: HDCZA and HorAngle.
#'
#' @param ID Numeric participant ID. This is used to locate corresponding files
#'   across wrist and hip GGIR outputs. Must match filename patterns.
#' @param time0 Start time as numeric `timenum` (e.g., POSIX seconds).
#' @param time1 End time as numeric `timenum`.
#'
#' @details
#' The function assumes the following folder structure and GGIR output organization:
#' - Wrist: `output_activebrainsLOGwrist/` and `output_actibateLOGwrist/`
#' - HDCZA: `output_HDCZA_bestPar/`
#' - HorAngle: `output_HorAngle_bestPar/`
#'
#' GGIR output must include:
#' - `meta/ms5.outraw/40_100_400/` or `35_100_400/` for time series data
#' - `results/QC/part4_nightsummary_sleep_full.csv` for SPT-window metadata
#'
#' Assumes that classification labels (`class_id`, `SleepPeriodTime`, `sib`, `invalid`)
#' and guider information are available in the loaded `mdat` objects.
#'
#' The function does not return a value but generates a 3-panel plot.
#'
#' @note This function is tightly coupled to GGIR output structure and internal
#' variable naming. Any change in GGIR output formatting may break it.

plotnight = function(ID = c(), time0 = c(), time1 = c()) {
  
  # local functions --------------
  changepoints = function(x) {
    Nvalues = length(x)
    if (Nvalues > 3) {
      changes = which(x[2:Nvalues] != x[1:(Nvalues - 1)])
      changes = sort(unique(c(1, changes, changes + 1, Nvalues)))
      if (length(changes) == 0) {
        changes = 1:Nvalues
      }
    } else {
      changes = 1:Nvalues
    } 
    return(changes)
  }  
  correctRect = function(starti, endi, NR, epochSize) {
    if (endi[length(endi)] > NR) {
      if (starti[length(starti)] < endi[length(endi)] - 1) {
        endi[length(endi)] = endi[length(endi)] - 1
      } else {
        starti = starti[1:(length(starti) - 1)]
        endi = endi[1:(length(endi) - 1)]
      }
    }
    invisible(list(starti = starti, endi = endi))
  }
  dec2ts = function(dec, date, epochSize) {
    date = ifelse(dec >= 24, as.Date(date) + 1, as.Date(date))
    date = as.Date(date, format = "%Y-%m-%d")
    dec[dec >= 24] = dec[dec >= 24] - 24 
    # Convert to total seconds
    total_seconds <- round(dec * 3600)
    
    # Round to nearest epochSize
    rounded_seconds <- round(total_seconds / epochSize) * epochSize
    
    # Convert back to HH:MM:SS
    hms <- sprintf("%02d:%02d:%02d",
                   (rounded_seconds %/% 3600) %% 24,
                   (rounded_seconds %% 3600) %/% 60,
                   rounded_seconds %% 60)
    # return timestamp
    return(as.POSIXct(paste(date, hms), tz = "Europe/Madrid"))
    
  }
  # end of local functions -------
  
  
  # find and load time series for wrist, hdcza, and horangle ---------
  mdat = filename = Lnames = NULL
  wrFiles = c(dir("data/raw/output_activebrainsLOGwrist/meta/ms5.outraw/40_100_400/",
                  full.names = T),
              dir("data/processed/output_actibateLOGwrist/meta/ms5.outraw/40_100_400/",
                  full.names = T))
  hdFiles = dir("data/processed/output_evaluationHDCZA/meta/ms5.outraw/35_100_400/",
                full.names = T)
  horFiles = dir("data/processed/output_evaluationHorAngle/meta/ms5.outraw/35_100_400/",
                 full.names = T)
  
  idChar = ifelse(ID < 10, paste0("00", ID),
                  ifelse(ID < 100, paste0("0", ID), ID))
  idGrep = ifelse(ID < 1000, paste0("^", idChar, "_t1"), paste0("^",idChar, "WRI"))
  wrFi = grep(idGrep, basename(wrFiles), ignore.case = T)
  hdFi = grep(gsub("WRI", "HIP", idGrep), basename(hdFiles), ignore.case = T)
  horFi = grep(gsub("WRI", "HIP", idGrep), basename(horFiles), ignore.case = T)
  
  load(wrFiles[wrFi]); wrist = mdat; wrName = filename; wrLnames = Lnames
  load(hdFiles[hdFi]); hdcza = mdat; hdName = filename; hdLnames = Lnames
  load(horFiles[horFi]); horangle = mdat; horName = filename; horLnames = Lnames
  
  # find and load part4 output for wrist, hdcza, and horangle ---------
  wrPart4 = rbind(read.csv("output_activebrainsLOGwrist/results/QC/part4_nightsummary_sleep_full.csv"),
                  read.csv("output_actibateLOGwrist/results/QC/part4_nightsummary_sleep_full.csv"))
  wrPart4 = wrPart4[grep(idGrep, wrPart4$ID),]
  hdPart4 = read.csv("output_HDCZA_bestPar/results/QC/part4_nightsummary_sleep_full.csv")
  hdPart4 = hdPart4[grep(gsub("WRI", "HIP", idGrep), hdPart4$ID, ignore.case = T),]
  horPart4 = read.csv("output_HorAngle_bestPar/results/QC/part4_nightsummary_sleep_full.csv")
  horPart4 = horPart4[grep(gsub("WRI", "HIP", idGrep), horPart4$ID, ignore.case = T),]
  # Simplify behavioural classes to sleep vs awake:
  behavioral_code_names = c("spt_sleep", "spt_wake", "wake")
  behavioral_codes = 0:2
  wrist$class_id[which(wrist$class_id %in% 1:4)] = 1
  wrist$class_id[which(wrist$class_id > 4)] = 2
  hdcza$class_id[which(hdcza$class_id %in% 1:4)] = 1
  hdcza$class_id[which(hdcza$class_id > 4)] = 2
  horangle$class_id[which(horangle$class_id %in% 1:4)] = 1
  horangle$class_id[which(horangle$class_id > 4)] = 2
  
  # rename and recategorize mdat sib and invalid
  if (length(wrist) == 0 | length(hdcza) == 0 | length(horangle) == 0) next
  if (nrow(wrist) == 0 | nrow(hdcza) == 0 | nrow(horangle) == 0) next
  names(wrist)[which(names(wrist) == "sibdetection")] = "sib"
  names(wrist)[which(names(wrist) == "invalidepoch")] = "invalid"
  wrist$sib[which(wrist$SleepPeriodTime == 1)] = 0
  names(hdcza)[which(names(hdcza) == "sibdetection")] = "sib"
  names(hdcza)[which(names(hdcza) == "invalidepoch")] = "invalid"
  hdcza$sib[which(hdcza$SleepPeriodTime == 1)] = 0
  names(horangle)[which(names(horangle) == "sibdetection")] = "sib"
  names(horangle)[which(names(horangle) == "invalidepoch")] = "invalid"
  horangle$sib[which(horangle$SleepPeriodTime == 1)] = 0
  
  # y labels
  ylabels_plot2 = c("SleepPeriodTime", "sibdetection", "invalidepoch")
  ylabels_plot2 = gsub("invalidepoch", "invalid", x = ylabels_plot2)
  ylabels_plot2 = gsub("SleepPeriodTime", "spt", x = ylabels_plot2)
  ylabels_plot2 = gsub("sibdetection", "sib", x = ylabels_plot2)
  ylabels_plot2 = tolower(ylabels_plot2)
  
  # loop through algorithms
  par(mfrow = c(3, 1), mar = c(3, 0, 1.5, 2.5))
  for (alg in c("wrist", "hdcza", "horangle")) {
    if (alg == "wrist") {
      mdat = wrist
      part4 = wrPart4
    } else if (alg == "hdcza") {
      mdat = hdcza
      part4 = hdPart4
    } else if (alg == "horangle") {
      mdat = horangle
      part4 = horPart4
    }
    
    # detect epoch size
    epochSize = diff(mdat$timenum[1:2])
    
    # subset mdat to period of interest
    mdat = mdat[mdat$timenum %in% time0:time1,]
    
    # generate plot
    window_duration = mdat$timenum[nrow(mdat)] - mdat$timenum[1]
    signalcolor = "dimgrey"
    
    # Prepare time tick points
    date = paste0(as.numeric(format(mdat$timestamp, "%d")), " ", format(mdat$timestamp, "%b"))
    hour = as.numeric(format(mdat$timestamp, "%H"))
    min = as.numeric(format(mdat$timestamp, "%M"))
    sec = as.numeric(format(mdat$timestamp, "%S"))
    ticks = which(min == 0 & sec == 0 & hour %in% seq(0, 24, by = 1))
    atTime = mdat$timestamp[ticks]
    XLIM = c(time0, time1)
    
    # start plotting
    #============================================
    # Acceleration and angle signal
    # scale 0 - 100, where bottom half is used for angle and top half for acceleration
    Ymin = 0; Ymax = 150
    accy = (mdat$ACC / 10) + 50
    
    # identify angle columns
    anglecols = sort(grep(pattern = "angle", x = colnames(mdat), value = TRUE))
    Nangles = length(anglecols)
    if (Nangles == 1) {
      ang1 = (((mdat[, anglecols] + 90) * 40) / 180)
    } else if (Nangles == 2) {
      ang1 = (((mdat[, anglecols[1]] + 90) * 40) / 180)
      ang2 = (((mdat[, anglecols[1]] + 90) * 40) / 180) #+ 20
    } else if (Nangles == 3) {
      ang1 = (((mdat[, anglecols[1]] + 90) * 40) / 180)
      ang2 = (((mdat[, anglecols[2]] + 90) * 40) / 180) #+ 13
      ang3 = (((mdat[, anglecols[3]] + 90) * 40) / 180) #+ 26
    }
    plot(0:1, 0:1,
         ylim = c(Ymin, Ymax), xlim = XLIM, 
         xaxt = 'n', axes = FALSE,
         xlab = "", ylab = "")
    cex_mtext = 0.8
    line = 0
    line_delta = 1
    
    # assign timestamp axis:
    mtext(text = hour[ticks], side = 1, line = line, cex = cex_mtext, at = atTime)
    mtext(text = "hour", side = 1, line = line, cex = cex_mtext,
          at = atTime[length(atTime)] + 5000, adj = 0)
    
    line = line + line_delta
    # with dates
    dateNow = as.numeric(format(mdat$timestamp[ticks], "%d"))
    changes = changepoints(dateNow)
    mtext(text = dateNow[changes], side = 1, line = line, cex = cex_mtext,
          at = atTime[changes])
    mtext(text = "date", side = 1, line = line, cex = cex_mtext,
          at = atTime[length(atTime)] + 5000, adj = 0)
    
    #============================================
    # add rectangular blocks to reflect wake sibs
    bin_ts = mdat$sib
    bin_ts[which(bin_ts != 1)] = 0
    freqtab = table(bin_ts)
    if (length(freqtab) > 1 || names(freqtab)[1] == "1") {
      starti = which(diff(c(0, bin_ts)) == 1)
      endi = which(diff(c(bin_ts, 0)) == -1) + 1
      newi = correctRect(starti, endi, NR = nrow(mdat), epochSize)
      t0 = mdat$timestamp[starti = newi$starti]
      t1 = mdat$timestamp[endi = newi$endi]
      y0 = 25
      y1 = 50
      col = "steelblue1"
      rect(xleft = t0, xright = t1, ybottom = y0, ytop = y1, col = col, border = FALSE)
    }
    # add rectangular blocks to reflect spt wakefulness
    bin_ts = ifelse(mdat$class_id == 1, 1, 0)
    freqtab = table(bin_ts)
    if (length(freqtab) > 1 || names(freqtab)[1] == "1") {
      starti = which(diff(c(0, bin_ts)) == 1)
      endi = which(diff(c(bin_ts, 0)) == -1) + 1
      newi = correctRect(starti, endi, NR = nrow(mdat), epochSize)
      t0 = mdat$timestamp[starti = newi$starti]
      t1 = mdat$timestamp[endi = newi$endi]
      y0 = 25
      y1 = 50
      col = "gold1"
      rect(xleft = t0, xright = t1, ybottom = y0, ytop = y1, col = col, border = FALSE)
    }
    # Add angle grid lines
    abline(h = c(10, 30), lty = 2, lwd = 0.3)
    if (Nangles > 1) {
      abline(h = c(0, 20, 40), lty = 3, lwd = 0.3)
    }
    # Add acc line
    lines(mdat$timestamp, accy, type = "l", col = signalcolor, lwd = 0.3)
    angleColor = ifelse(Nangles > 1, yes = "orange", no = signalcolor)
    # Add angle lines on top
    if (Nangles > 0) {
      lines(mdat$timestamp, ang1, type = "l", lwd = 0.3,
            col = ifelse("angley" %in% colnames(mdat), angleColor, "green"))
    }
    if (Nangles > 1) {
      lines(mdat$timestamp, ang2, type = "l", col = "red", lwd = 0.3)
    }
    if (Nangles > 2) {
      lines(mdat$timestamp, ang3, type = "l", 
            col = ifelse("angley" %in% colnames(mdat), "green", angleColor), lwd = 0.3)
    }
    text(x = mdat$timestamp[1], y = 60, labels = "Acceleration",
         pos = 4, cex = 0.7, col = signalcolor, font = 2)
    textAngle = ifelse(Nangles > 1, yes = "Angles", no = "Angle")
    text(x = mdat$timestamp[1], y = 40, labels = textAngle,
         pos = 4, cex = 0.7, col = signalcolor, font = 2)
    
    # Highlight invalid epochs as hashed area on top of all rects
    freqtab = table(mdat$invalid)
    if (length(freqtab) > 1 || names(freqtab)[1] == "1") {
      starti = which(diff(c(0, mdat$invalid)) == 1)
      endi = which(diff(c(mdat$invalid, 0)) == -1) + 1
      newi = correctRect(starti, endi, NR = nrow(mdat), epochSize)
      t0 = mdat$timestamp[newi$starti]
      t1 = mdat$timestamp[newi$endi]
      y0 = 5; y1 = 145
      transparantWhite = grDevices::adjustcolor(col = "white", alpha.f = 0.8)
      rect(xleft = t0, xright = t1, ybottom = y0, ytop = y1,
           col = transparantWhite, lwd = 0.8, border = "grey")
    }
    
    # guider onset/wake rectangles:
    guider_onsets = dec2ts(dec = part4$guider_onset,
                             date = part4$calendar_date,
                             epochSize = epochSize)
    guider_wakes = dec2ts(dec = part4$guider_wakeup,
                             date = part4$calendar_date,
                             epochSize = epochSize)
    guider_edges = which(mdat$timestamp %in% c(guider_onsets, guider_wakes))
    guider_onsets = which(mdat$timestamp %in% c(guider_onsets))
    guider_wakes = which(mdat$timestamp %in% c(guider_wakes))
    
    # correct guider edges
    while (length(guider_wakes) != length(guider_onsets)) {
      if (guider_wakes[1] < guider_onsets[1]) {
        guider_onsets = c(1, guider_onsets)
      }
    }
    
    # guider rectangle
    if (length(guider_edges) > 0) {
      rect(xleft = mdat$timestamp[guider_onsets], 
           xright = mdat$timestamp[guider_wakes],
           ybottom = 105, ytop = 130,
           border = "black", lwd = 1.5, lty = 2)
      # add text labels for guider being used
      guider_names = c('unknown', 'Sleep log', 'HDCZA', 'setwindow', 
                       'L512', 'HorAngle', 'NotWorn', 'markerbutton',
                       'HLRB', 'MotionWare')
      guider_name =  paste0(guider_names[mdat$guider[guider_onsets] + 1])        
      text(x = colMeans(rbind(mdat$timestamp[guider_onsets],
                              mdat$timestamp[guider_wakes])),
           y = 117.5, labels = guider_name)
    }
    # Sleep Period Time limits
    wakes = which(diff(mdat$SleepPeriodTime) == -1)
    onsets = which(diff(mdat$SleepPeriodTime) == 1)
    # correct guider edges
    while (length(wakes) != length(onsets)) {
      if (wakes[1] < onsets[1]) {
        onsets = c(1, onsets)
      }
    }
    window_edges = c(onsets, wakes)
    if (length(window_edges) > 0) {
      segments(x0 = mdat$timestamp[window_edges],
               x1 = mdat$timestamp[window_edges],
               y0 = -2, y1 = 140,
               col = "steelblue4", lwd = 1.5)
      segments(x0 = mdat$timestamp[onsets],
               x1 = mdat$timestamp[wakes],
               y0 = 140, y1 = 140,
               col = "steelblue4", lwd = 1.5)
      text(x = colMeans(rbind(mdat$timestamp[onsets],
                              mdat$timestamp[wakes])),
           y = 140, pos = 3, labels = "Sleep Period Time", 
           col = "steelblue4", xpd = T)
    }
  } 
}

