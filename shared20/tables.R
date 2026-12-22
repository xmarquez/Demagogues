# Public aggregates. Keep model weights, page predictions and books in exports/.
perf <- m |>
  group_by(year,frame,target,other,mask) |>
  summarise(pages=first(pages),hits=first(hits),prevalence=first(prevalence),test_books=first(test_books),
            both_books=first(both_books),last_steps=sum(step==path),min_ap=min(ap),max_ap=max(ap),
            min_roc=min(roc),max_roc=max(roc),across(c(ap,roc,book_auc,f1,loss),mean),.groups="drop")
support <- r |>
  group_by(year,frame,target,other,mask,word) |>
  summarise(draws=n(),median_rank=median(rank),mass=sum(mass)/5,.groups="drop") |>
  arrange(year,frame,mask,target,other,desc(draws),median_rank,desc(mass),word)
sim <- s |>
  group_by(year,frame,target,other,mask,comparison) |>
  summarise(pairs=n(),across(c(js_bits,cosine,overlap50),mean),.groups="drop")
stopifnot(all(sim$pairs==c(matched=5,different=20,within=10)[sim$comparison]))
trans <- tr |>
  group_by(year,frame,source,target,scope) |>
  summarise(pages=first(pages),hits=first(hits),prevalence=first(prevalence),
            across(c(ap,own_ap,roc,own_roc),mean),.groups="drop")
flags <- perf |> filter(mask=="shared",target=="democracy") |>
  transmute(year,frame,democracy_hits=hits,sparse=frame=="union" & hits<150,anchor=year %in% pilot)
gaps <- gaps20(sim) |> left_join(flags,by=c("year","frame")) |> arrange(frame,mask,comparison,year)
stopifnot(nrow(gaps)==n*2*length(masks),all(is.finite(gaps$js_gap)))
# Ensure the recreated pilot data agree with the original corrected public tables.
for(name in c("performance","similarity","transfer")) {
  ref <- read_csv("data/corrected_20261222/v6",name)
  got <- switch(name,performance=filter(perf,mask!="strict"),similarity=filter(sim,mask=="shared",comparison=="matched"),transfer=trans)
  got <- got[got$year %in% pilot,,drop=FALSE]
  if("other" %in% names(got)) got$other[got$other==""] <- NA_character_
  keys <- intersect(c("year","frame","target","other","source","scope","mask"),intersect(names(ref),names(got)))
  cols <- intersect(names(ref),names(got))
  ordered <- function(x) as.data.frame(arrange(x,across(all_of(keys)))[cols])
  cmp <- all.equal(ordered(ref),ordered(got),check.attributes=FALSE,tolerance=1e-8)
  if(!isTRUE(cmp)) stop(name,": ",paste(cmp,collapse=" "))
}
emit(m,"scores")
emit(perf,"performance")
emit(m |> filter(step==path),"last_penalty")
emit(r,"rankings")
emit(support,"support")
emit(s,"similarity_draws")
emit(sim,"similarity")
emit(gaps,"gaps")
emit(tr,"transfer_draws")
emit(trans,"transfer")
emit(pull20("patterns"),"patterns")
print(gaps |> filter(frame=="intersection",comparison=="matched") |>
      select(year,mask,js_gap,cosine_gap,overlap_gap,lf_js),digits=3)
print(m |> count(mask,at_end=step==path))
print(filter(flags,sparse))
if(mode=="full") {
  fresh <- gaps |> filter(!anchor)
  contrasts <- bind_rows(all=fresh, supported=filter(fresh,!sparse),.id="subset") |>
    group_by(subset,frame,mask,comparison) |> group_modify(~contrast20(.x)) |> ungroup()
  emit(contrasts,"contrasts")
  print(as.data.frame(contrasts |> filter(subset=="all",metric=="js_gap")),digits=3)
}
cat("Verified",nrow(m),"fits and",nrow(s),"pairings in",out,"\n")
