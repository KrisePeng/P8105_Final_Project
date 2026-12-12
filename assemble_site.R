library(xml2)
read <- function(p) read_html(p, encoding='UTF-8', options=c('RECOVER','NOERROR','NOWARNING','HUGE'))
tpl <- function(n) read(file.path(root,'website_templates',paste0(n,'.html')))
src <- function(n) read(file.path(raw,paste0(n,'.html')))
one <- xml_find_first; many <- xml_find_all
exists_node <- function(x) !inherits(x,'xml_missing')
cls <- function(c) paste0("contains(concat(' ',normalize-space(@class),' '),' ",c," ')")
byclass <- function(c) paste0('.//*[',cls(c),']')
byid <- function(id) paste0('.//*[@id="',id,'"]')
replace <- function(a,b) {stopifnot(exists_node(a),exists_node(b)); xml_replace(a,b)}
clear <- function(a) {stopifnot(exists_node(a)); xml_remove(xml_contents(a)); invisible(a)}
add <- function(a,b) xml_add_child(a,b)
save <- function(s,n) write_html(s,file.path(output,paste0(n,'.html')))
deps <- function(s,r) {
 h <- one(s,'//head'); rh <- one(r,'//head')
 for (x in many(h,'.//script[@src]|.//link[@href]')) {u <- c(xml_attr(x,'src'),xml_attr(x,'href')); if(any(startsWith(u[!is.na(u)],'site_libs/'))) xml_remove(x)}
 for (x in many(rh,'.//script[@src]|.//link[@href]')) {u <- c(xml_attr(x,'src'),xml_attr(x,'href')); if(any(grepl('jquery|htmlwidgets|plotly|crosstalk|typedarray|htmltools|leaflet|font-awesome|datatables|d3|proj4|selectize|nouislider|dygraphs|echarts|html-fill',u))) add(h,x)}
}
for(n in c('rq1','rq2','rq3','report','about')) {
 s<-tpl(n); r<-src(n); deps(s,r); a<-one(s,'//article'); h<-one(r,byid('header')); stopifnot(exists_node(h))
 if(n=='about') {
  for(id in c('on-this-website','code-and-data')) replace(one(a,byid(id)),one(r,byid(id)))
  replace(one(a,'.//p'),one(h,'following-sibling::p[1]'))
  team<-one(r,byid('the-team')); if(!exists_node(team)) team<-one(r,byid('team'))
  if(exists_node(team)) for(m in many(a,byclass('member-name'))) stopifnot(grepl(xml_text(m),xml_text(team),fixed=TRUE))
 } else {
  tools<-one(a,byclass('page-tools')); nxt<-one(a,byclass('next'))
  # Copy preserved nodes before clearing their parent.
  holder<-xml_root(read_xml('<holder/>')); if(exists_node(tools)) add(holder,tools); if(exists_node(nxt)) add(holder,nxt)
  clear(a); tools<-one(holder,byclass('page-tools')); if(exists_node(tools)) add(a,tools)
  for(x in xml_children(xml_parent(h))) if(!identical(xml_attr(x,'id'),'header') && !xml_name(x)%in%c('style','script') && !grepl('navbar',paste(xml_attr(x,'class')))) add(a,x)
  xml_remove(many(a,'.//style'))
  for(pre in many(a,paste0('.//pre[',cls('r'),']'))) {d<-xml_root(read_xml('<details class="codefold"><summary>Show R code</summary></details>')); add(d,pre); replace(pre,d)}
  nxt<-one(holder,byclass('next')); if(exists_node(nxt)) add(a,nxt)
  toc<-one(s,byclass('toc')); if(exists_node(toc)) {xml_remove(many(toc,'.//a')); for(sec in many(a,paste0('.//*[@id and ',cls('section'),' and ',cls('level2'),']'))) {link<-xml_add_child(toc,'a',href=paste0('#',xml_attr(sec,'id'))); xml_text(link)<-xml_text(one(sec,'.//h2'))}}
  for(link in many(s,paste0(byclass('report-contents'),'//a[starts-with(@href,"#")]'))) stopifnot(exists_node(one(s,byid(sub('^#','',xml_attr(link,'href'))))))
 }
 title<-one(h,'.//h1'); target<-one(s,paste0(byclass('articlehead'),'//h1')); if(exists_node(title)&&exists_node(target)) xml_text(target)<-xml_text(title)
 save(s,n)
}
s<-tpl('index'); r<-src('index'); deps(s,r)
k<-many(r,paste0(byclass('kpi-grid'),substring(byclass('kpi'),2))); targets<-many(s,paste0(byclass('v8-metrics'),'/div')); stopifnot(length(k)==4,length(targets)==4)
for(i in seq_along(k)) {
  value_node <- one(targets[[i]], './/b')
  label_node <- one(targets[[i]], './/span')
  stopifnot(exists_node(value_node), exists_node(label_node))
  xml_text(value_node) <- xml_text(one(k[[i]], byclass('kpi-value')))
  xml_text(label_node) <- xml_text(one(k[[i]], byclass('kpi-label')))
}
for(id in c('why-this-matters','data','the-team')) {new<-one(r,byid(id)); if(id=='why-this-matters') {# retain widget separately until copied
 widget<-one(new,byclass('html-widget')); stopifnot(exists_node(widget)); payload<-one(r,paste0('//script[@data-for="',xml_attr(widget,'id'),'"]')); stopifnot(exists_node(payload)); mapbox<-one(s,byclass('map-visual')); clear(mapbox); add(mapbox,widget); add(mapbox,payload); for(x in xml_children(new)) if(!xml_name(x)%in%c('h2','p')) xml_remove(x)
 }; replace(one(s,byid(id)),new)}
for(pair in list(c('v8-question','our-questions'),c('storycopy','what-we-found'))) {a<-many(s,paste0(byclass(pair[1]),'//p')); b<-many(r,paste0(byid(pair[2]),'//li')); stopifnot(length(a)==length(b)); for(i in seq_along(a)) {if(pair[1]=='v8-question') xml_text(a[[i]])<-trimws(sub('^[^:]*:','',xml_text(b[[i]]))) else {clear(a[[i]]); for(x in xml_contents(b[[i]])) add(a[[i]],x)}}}
save(s,'index')
s<-tpl('methods'); r<-read(file.path(output,'report.html')); replace(one(one(s,'//article'),byid('data')),one(one(r,'//article'),byid('data'))); deps(s,src('report')); save(s,'methods')
s<-src('dashboard'); st<-xml_add_child(one(s,'//head'),'style'); xml_text(st)<-paste(readLines(file.path(root,'website_templates','dashboard.css'),warn=FALSE),collapse='\n'); save(s,'dashboard-panel'); save(tpl('dashboard'),'dashboard')
for(f in c('site_libs','index_files','rq1_files','rq2_files','rq3_files','report_files','about_files','dashboard_files')) if(dir.exists(file.path(raw,f))) stopifnot(file.copy(file.path(raw,f),output,recursive=TRUE))
for(f in c('styles.css','page-tools.js','winter.webp','weather.webp','housing.webp','radiator.webp')) stopifnot(file.copy(file.path(root,f),output))
for(f in list.files(output,pattern='\\.html$',full.names=TRUE)) {s<-read(f); for(x in many(s,'//*[@src]|//link[@href]')) {u<-xml_attr(x,'src'); if(is.na(u)) u<-xml_attr(x,'href'); u<-sub('[?#].*$','',u); if(nzchar(u)&&!grepl('^(https?:|data:|mailto:|//|javascript:)',u)&&!file.exists(file.path(output,u))) stop('Missing resource: ',basename(f),': ',u)}}
