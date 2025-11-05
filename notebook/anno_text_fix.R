anno_text_fix = function(x, which = c("column", "row"), gp = gpar(), 
                     rot = guess_rot(), just = guess_just(), 
                     offset = guess_location(), location = guess_location(),
                     width = NULL, height = NULL, show_name=F) {
  
  ef = function() NULL
  which = match.arg(which)[1]

  on.exit(ef())
  n = length(x)
  
  guess_rot = function() {
    ifelse(which == "column", 90, 0)
  }
  
  guess_just = function() {
    ifelse(which == "column", "right", "left")
  }
  
  guess_location = function() {
    unit(ifelse(which == "column", 1, 0), "npc")
  }
  
  rot = rot[1] %% 360
  just = just[1]
  if(!missing(offset)) {
    warning_wrap("`offset` is deprecated, use `location` instead.")
    if(missing(location)) {
      location = offset
    }
  }
  location = location[1]
  if(!inherits(location, "unit")) {
    location = unit(location, "npc")
  }
  
  if(which == "column") {
    if("right" %in% just) {
      if(rot < 180) {
        location = location - 0.5*grobHeight(textGrob("A", gp = gp))*abs(cos(rot/180*pi))
      } else {
        location = location + 0.5*grobHeight(textGrob("A", gp = gp))*abs(cos(rot/180*pi))
      }
    } else if("left" %in% just) {
      if(rot < 180) {
        location = location + 0.5*grobHeight(textGrob("A", gp = gp))*abs(cos(rot/180*pi))
      } else {
        location = location - 0.5*grobHeight(textGrob("A", gp = gp))*abs(cos(rot/180*pi))
      }
    }
  }
  
  if(which == "column") {
    if(missing(height)) {
      height = max_text_width(x, gp = gp)*abs(sin(rot/180*pi)) + grobHeight(textGrob("A", gp = gp))*abs(cos(rot/180*pi))
      height = convertHeight(height, "mm")
      message('Setting height 1')
      message(height)
    }
    if(missing(width)) {
      width = unit(1, "npc")
    }
  }
  if(which == "row") {
    if(missing(width)) {
      width = max_text_width(x, gp = gp)*abs(cos(rot/180*pi)) + grobHeight(textGrob("A", gp = gp))*abs(sin(rot/180*pi))
      width = convertWidth(width, "mm")
    }
    if(missing(height)) {
      message('Setting height')
      height = unit(1, "npc")
      message('Setting height 2')
    }
  }
  
  anno_size = list(width = width, height = height)
  
  value = x
  
  row_fun = function(index) {
    n = length(index)
    gp = subset_gp(gp, index)
    gp2 = gp
    if("border" %in% names(gp2)) gp2$col = gp2$border
    if("fill" %in% names(gp2)) {
      if(!"border" %in% names(gp2)) gp2$col = gp2$fill
    }
    if(any(c("border", "fill") %in% names(gp2))) {
      grid.rect(y = (n - seq_along(index) + 0.5)/n, height = 1/n, gp = gp2)
    }
    
    grid.text(value[index], location, (n - seq_along(index) + 0.5)/n, gp = gp, just = just, rot = rot)
    # if(add_lines) {
    # 	if(n > 1) {
    # 		grid.segments(0, (n - seq_along(index)[-n])/n, 1, (n - seq_along(index)[-n])/n, default.units = "native")
    # 	}
    # }
  }
  column_fun = function(index, k = NULL, N = NULL, vp_name = NULL) {
    n = length(index)
    gp = subset_gp(gp, index)
    gp2 = gp
    if("border" %in% names(gp2)) gp2$col = gp2$border
    if("fill" %in% names(gp2)) {
      if(!"border" %in% names(gp2)) gp2$col = gp2$fill
    }
    if(any(c("border", "fill") %in% names(gp2))) {
      grid.rect(x = (seq_along(index) - 0.5)/n, width = 1/n, gp = gp2)
    }
    
    grid.text(value[index], (seq_along(index) - 0.5)/n, location, gp = gp, just = just, rot = rot)
  }
  
  if(which == "row") {
    fun = row_fun
  } else if(which == "column") {
    fun = column_fun
  }
  
  anno = AnnotationFunction(
    fun = fun,
    fun_name = "anno_text",
    which = which,
    width = width,
    height = height,
    n = n,
    var_import = list(value, gp, just, rot, location),
    show_name = show_name
  )
  
  anno@subset_rule$value = subset_vector
  anno@subset_rule$gp = subset_gp

  return(anno)
}