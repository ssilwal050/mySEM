# Shared APA-style summary for on-screen analysis, Word and PDF exports.
model_summary <- function(z,dataset_name) {
  a <- z$pe[z$pe$op %in% c('~','=~',':=','~~') & !(z$pe$op=='~~' & z$pe$lhs==z$pe$rhs),]
  tab <- data.frame(Term=label_path(a),B=a$est,SE=a$se,Std=a$std.all,
                    Lower=a$ci.lower,Upper=a$ci.upper,p=pval(a$pvalue))
  r <- z$pe[z$pe$op=='r2',]
  study('Structural equation model',paste(dataset_name,'·',method_note(z)),
    section('Model fit',paste(global_note(z),paste(fit_story(z),collapse=' '),if(z$df>0)
      sprintf('%s CFI, TLI and RMSEA. The 90%% RMSEA interval is [%s, %s]. Consider model complexity and residuals before drawing conclusions. [5, 6]',tools::toTitleCase(z$family),fmt(z$ci[1]),fmt(z$ci[2])) else ''),
      if(z$df>0) as.data.frame(as.list(z$values))),
    section('Parameter estimates','B is the original-scale estimate. SE and 95% confidence limits refer to B. Std is fully standardized. The two-sided p value uses a normal reference. Fixed coefficients set a scale. [1]',tab),
    section('Explained variance','R² describes in-sample explained variation, without establishing causality.',data.frame(Variable=r$lhs,R2=r$est)),
    if(NROW(z$rel)) section('Measurement quality','Omega estimates composite reliability. AVE summarizes the variance captured by each factor. [7, 8]',z$rel),
    if(NROW(z$extra$pairs)) section('Discriminant validity',paste('HTMT uses',z$extra$n,'complete cases. Review marks correlations reaching either root AVE. [22]'),z$extra$pairs),
    if(NROW(z$residual)) section('Largest residuals','Positive standardized residuals indicate underpredicted associations.',z$residual),
    if(NROW(z$extra$mi)) section('Exploratory modification indices','Expected changes are approximate and require theoretical justification and independent validation. [23]',z$extra$mi),
    section('Model specification',z$syntax),
    refs=c(1:10,if(identical(z$config$kind,'cfa'))12,if(identical(z$config$kind,'democracy'))32,13,22,23,28,30))
}
report_parts <- function(res) {
  parts <- list()
  add <- function(type,value) parts[[length(parts)+1]] <<- list(type=type,value=value)
  add('title',res$title)
  add('text',res$note)
  if(length(res$warnings)) add('text',paste('Caution.',paste(res$warnings,collapse=' ')))
  count <- 0
  for(s in res$sections){
    if(is.null(s)) next
    if(NROW(s$table)){
      count <- count+1
      add('label',paste('Table',count))
    }
    add('section',s$title)
    if(NROW(s$table)){
      d <- as.data.frame(s$table)
      d[] <- lapply(d,function(v) if(is.numeric(v) && !is.integer(v)) fmt(v) else as.character(v))
      add('table',d)
    }
    add('text',s$text)
  }
  add('section','Method references')
  for(i in unique(res$refs)) add('text',paste0('[',i,'] ',paste(sources[[i]],collapse=' ')))
  add('text',paste('SEM Studio ·',R.version.string,'· lavaan',packageVersion('lavaan')))
  parts
}
word_report <- function(res,file) {
  doc <- officer::read_docx()
  for(piece in report_parts(res)){
    x <- piece$value
    if(piece$type=='table'){
      doc <- officer::body_add_table(doc,x,style='Normal Table')
    } else {
      f <- officer::fp_text(font.family='Times New Roman',font.size=if(piece$type=='title') 16 else 12,
             bold=piece$type %in% c('title','label'),italic=piece$type=='section')
      for(line in strsplit(x,'\n')[[1]])
        doc <- officer::body_add_fpar(doc,officer::fpar(officer::ftext(line,f)))
    }
  }
  target <- tempfile(fileext='.docx')
  on.exit(unlink(target))
  print(doc,target=target)
  check(file.copy(target,file,overwrite=TRUE),'Could not save the Word document.')
}
pdf_report <- function(res,file) {
  grDevices::cairo_pdf(file,width=8.5,height=11,onefile=TRUE,family='serif')
  on.exit(grDevices::dev.off())
  page <- 0; y <- 0
  draw <- function(x,pos=50,size=11,font=1) text(pos,y,x,adj=c(0,1),cex=size/12,font=font,col='#1d2a36')
  fresh <- function(){
    page <<- page+1
    par(mar=rep(0,4),xaxs='i',yaxs='i')
    plot.new();plot.window(c(0,612),c(0,792))
    y <<- 760
    draw(paste('SEM STUDIO    /    ANALYSIS REPORT                                     ',page),size=9,font=2)
    y <<- 731
  }
  space <- function(h) if(y-h<45) fresh()
  # Wrap by rendered width, including long names without spaces.
  wrap <- function(s,width,size) {
    chars <- strsplit(as.character(s),'')[[1]]
    if(!length(chars))return('')
    widths <- strwidth(chars,cex=size/12)
    lines <- character()
    while(length(chars)){
      n <- max(1,sum(cumsum(widths)<width))
      spaces <- which(chars[seq_len(n)]==' ')
      if(n<length(chars) && length(spaces) && max(spaces)>n/2)n <- max(spaces)
      lines <- c(lines,trimws(paste(chars[seq_len(n)],collapse='')))
      chars <- chars[-seq_len(n)];widths <- widths[-seq_len(n)]
    }
    lines
  }
  fresh()
  for(piece in report_parts(res)){
    x <- piece$value
    if(piece$type!='table'){
      size <- switch(piece$type,title=18,section=13,11)
      font <- switch(piece$type,title=2,label=2,section=3,1)
      if(piece$type!='text')space(104)
      for(line in strsplit(x,'\n')[[1]]) for(value in wrap(line,510,size)){
        space(size+7);draw(value,size=size,font=font);y <- y-size-6
      }
      y <- y-8
    } else {
      cols <- ncol(x)
      w <- vapply(seq_along(x),function(i) min(158,max(strwidth(c(names(x)[i],x[[i]]),cex=.8))+14),numeric(1))
      widths <- 512*w/sum(w)
      positions <- 50+c(0,cumsum(widths))
      rows <- rbind(names(x),as.matrix(x))
      line <- function() segments(50,y,562,y,col='#444444')
      row <- function(i){
        cells <- lapply(seq_len(cols),function(j)wrap(rows[i,j],widths[j]-6,9))
        h <- max(lengths(cells))*13+6
        if(i>1 && y-h<45){ fresh();row(1) }
        if(i==1)line()
        y <<- y-4
        for(j in seq_len(cols)){
          for(k in seq_along(cells[[j]]))
            text(positions[j]+2,y-(k-1)*13,cells[[j]][k],adj=c(0,1),font=if(i==1)2 else 1,cex=.75)
        }
        y <<- y-h+4
        if(i==1 || i==nrow(rows))line()
      }
      space(66)
      for(i in seq_len(nrow(rows)))row(i)
      y <- y-10
    }
  }
}
