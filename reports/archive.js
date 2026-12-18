(() => {
"use strict";
const init = () => {
 const a = JSON.parse(document.getElementById("rqm-data").textContent);
 const el = id => document.getElementById("rqm-"+id);
 const rows = x => Array.isArray(x) ? x : x ? [x] : [];
 const fmt = x => x === null || x === undefined ? "Unavailable" :
   typeof x === "number" ? (Number.isFinite(x) ? Number(x.toPrecision(8)).toString() : "Unavailable") :
   typeof x === "boolean" ? (x ? "Yes" : "No") : typeof x === "object" ? JSON.stringify(x) : String(x);
 const labels={series_id:"Series",requested_n:"Requested periods",n:"Eligible periods",rank_eligible:"Ranking eligible",direction_share:"Direction share (%)",level_n:"Eligible level periods",RMAR_rank_eligible:"RMAR eligible",short_rank_eligible:"Short MAGR eligible",annual_rank_eligible:"Annual MAGR eligible",item:"Item",value:"Value",metric:"Indicator",unit:"Unit"};
 const label = x => labels[x] || x.replace(/_/g," ").replace(/^./,c=>c.toUpperCase());
 const add = (parent,tag,value) => {const n=document.createElement(tag);n.textContent=value;parent.appendChild(n);return n;};
 const table = (parent,data,cols) => {
  const d=rows(data); if(!d.length){add(parent,"p","No stored results.");return;}
  const keys=cols || Object.keys(d[0]); const t=document.createElement("table");t.className="table table-striped";
  const h=t.createTHead().insertRow();keys.forEach(k=>add(h,"th",label(k)));
  const body=t.createTBody();d.forEach(r=>{const tr=body.insertRow();keys.forEach(k=>add(tr,"td",fmt(r[k])));});
  parent.appendChild(t);
 };
 const metricFmt=v=>{
   if(typeof v!=="number"||!Number.isFinite(v))return "Unavailable";
   const a=Math.abs(v);
   if(v===0)return "0.0000";
   if(a<0.0001||a>=1000000)return v.toExponential(3);
   if(a<0.001)return Number(v.toPrecision(3)).toString();
   return v.toFixed(4);
 };
 const cards=(parent,items,metric=false)=>{
   const grid=add(parent,"div","");grid.className="rqm-cards"+(metric?" rqm-metric-cards":"");
   items.forEach(([k,v,unit])=>{
     const card=add(grid,"div","");card.className="rqm-card";
     add(card,"div",k).className="rqm-label";
     const value=add(card,"div",metric?metricFmt(v):fmt(v));value.className="rqm-value";
     if(metric&&typeof v==="number"&&Number.isFinite(v))value.title=String(v);
     if(metric&&unit)add(card,"div",unit==="pp"?"percentage points":unit).className="rqm-metric-unit";
   });
 };
 const kv=(parent,x)=>table(parent,Object.entries(x||{}).map(([k,v])=>({item:label(k),value:fmt(v)})));
 const freq=f=>f===12?"Monthly":f===4?"Quarterly":fmt(f);
 const percent=x=>typeof x==="number"?x*100:null;
 const all=rows(a.series);
 let active=all[0], visible=all;
 const groupKey=m=>JSON.stringify([m.frequency,m.from,m.to]);
 cards(el("context"),[["Component",a.component_label],["Analyzed series",all.length],["Complete level samples",rows(a.coverage).reduce((n,g)=>n+g.level_complete_n,0)+" / "+all.length],["Stored diagnostic results",all.reduce((n,s)=>n+Object.values(s.diagnostics||{}).filter(Boolean).length,0)]]);
 const coverage=rows(a.diagnostic_coverage);
 if(coverage.length){
   const host=el("diagnostic-coverage");
   add(host,"h3","Diagnostic coverage");
   cards(host,[["Requested result sets",coverage.length],["New result sets",coverage.filter(r=>r.execution==="new").length],["Reused result sets",coverage.filter(r=>r.execution==="reused").length],["Runner failures",coverage.filter(r=>r.execution==="runner_failed").length]]);
   const names={level:"Level",short:"Short-term growth",annual:"Annual growth"};
   table(host,Object.keys(names).filter(m=>coverage.some(r=>r.measure===m)).map(m=>{
     const g=coverage.filter(r=>r.measure===m);
     return {measure:names[m],requested:g.length,stored:g.filter(r=>r.execution!=="runner_failed").length,failed:g.filter(r=>r.execution==="runner_failed").length,computed_methods:g.reduce((n,r)=>n+r.computed_methods,0),total_methods:g.reduce((n,r)=>n+r.total_methods,0)};
   }));
   add(host,"p","Execution coverage does not establish statistical quality or satisfaction of model assumptions. Unadjusted p-values are not portfolio-wide quality classifications.");
   const ledger=add(host,"details","");add(ledger,"summary","Series-level execution ledger");table(ledger,coverage);
 }
 const details=document.createElement("details");add(details,"summary","Comparison context");el("context").appendChild(details);
 kv(details,{...a.provenance,component:a.component_label,generated_utc:a.generated_utc,window_mode:a.window_spec.mode,series_count:all.length});
 const overview=rows(a.portfolio.metrics).map(m=>({series_id:m.series_id,frequency:freq(m.frequency),from:m.window_start,to:m.window_end,
   "RMAR (%)":percent(m.RMAR),"Short MAGR (pp)":m.MAGR_short,"Annual MAGR (pp)":m.MAGR_annual,
   level_n:m.n_level,requested_n:m.requested_n,RMAR_rank_eligible:m.RMAR_rank_eligible,
   short_rank_eligible:m.growth_rank_eligible_short,annual_rank_eligible:m.growth_rank_eligible_annual}));
 const filter=add(el("overview"),"label","Filter portfolio: ");
 const input=document.createElement("input");input.type="search";filter.appendChild(input);
 const overviewTable=document.createElement("div");overviewTable.className="rqm-table-scroll";overviewTable.tabIndex=0;overviewTable.setAttribute("role","region");overviewTable.setAttribute("aria-label","Portfolio indicators");el("overview").appendChild(overviewTable);
 const group=document.createElement("select");group.setAttribute("aria-label","Comparable group");el("overview").insertBefore(group,overviewTable);
 const opt=add(group,"option","All comparable groups");opt.value="";
 [...new Map(overview.map(m=>[groupKey(m),m])).entries()].forEach(([k,m])=>{const o=add(group,"option",m.frequency+" · "+m.from+" – "+m.to);o.value=k;});
 const eligible={"RMAR (%)":"RMAR_rank_eligible","Short MAGR (pp)":"short_rank_eligible","Annual MAGR (pp)":"annual_rank_eligible"};
 let sortKey="series_id", direction=1;
 const hint=add(el("overview"),"p","Click a column heading to sort. Select a comparable group to order revision metrics.");
 hint.className="rqm-sort-hint";el("overview").insertBefore(hint,overviewTable);
 const renderOverview=()=>{
   overviewTable.replaceChildren();
   const key=eligible[sortKey]&&!group.value?"series_id":sortKey;
   const dir=key===sortKey?direction:1;
   const d=overview.filter(m=>(!group.value||groupKey(m)===group.value)&&String(m.series_id).toLowerCase().includes(input.value.toLowerCase()));
   const value=m=>eligible[key]&&m[eligible[key]]!==true?null:m[key];
   d.sort((x,y)=>{
     const a=value(x),b=value(y);
     const missing=v=>v===null||v===undefined||(typeof v==="number"&&!Number.isFinite(v));
     if(missing(a)!==missing(b))return missing(a)?1:-1;
     const cmp=missing(a)?0:typeof a==="number"&&typeof b==="number"?a-b:String(a).localeCompare(String(b));
     return dir*cmp||String(x.series_id).localeCompare(String(y.series_id));
   });
   table(overviewTable,d);
   overviewTable.querySelectorAll("thead th").forEach((th,i)=>{
     const k=Object.keys(overview[0])[i];th.replaceChildren();
     const btn=add(th,"button",label(k)+(k===key?(dir===1?" ▲":" ▼"):""));
     btn.type="button";btn.className="rqm-sort-button";
     btn.disabled=Boolean(eligible[k]&&!group.value);
     if(btn.disabled)btn.title="Select a comparable group first";
     th.setAttribute("aria-sort",k===key?(dir===1?"ascending":"descending"):"none");
     btn.addEventListener("click",()=>{direction=sortKey===k?-direction:eligible[k]?-1:1;sortKey=k;renderOverview();const next=overviewTable.querySelectorAll("thead button")[i];if(next)next.focus();});
   });
   overviewTable.querySelectorAll("tbody tr").forEach((tr,i)=>{
     const cell=tr.cells[0];cell.replaceChildren();const btn=add(cell,"button",String(d[i].series_id));btn.type="button";btn.className="rqm-series-link";btn.addEventListener("click",()=>{active=all.find(s=>s.id===d[i].series_id);el("search").value="";refreshOptions();document.getElementById("series-explorer").scrollIntoView({block:"start"});el("series").focus({preventScroll:true});});
     Object.keys(d[i]).forEach((k,j)=>{
       if(k==="from"||k==="to")tr.cells[j].classList.add("rqm-period");
       if(eligible[k]&&typeof d[i][k]==="number"&&Number.isFinite(d[i][k])){
         const v=d[i][k];tr.cells[j].textContent=v!==0&&Math.abs(v)<0.0001?v.toExponential(3):v.toFixed(4);
         tr.cells[j].title=String(v);
       }
     });
   });
 }; group.addEventListener("change",renderOverview);
 input.addEventListener("input",renderOverview);renderOverview();
 kv(el("validation"),a.validation.summary);table(el("validation"),a.coverage);table(el("validation"),a.validation.warnings);
 kv(el("software"),{schema:a.schema_version,R:a.software.R,...a.software.packages});
 const select=el("series");
 const refreshOptions=()=>{
   visible=all.filter(s=>String(s.id).toLowerCase().includes(el("search").value.toLowerCase()));
   select.replaceChildren();visible.forEach(s=>{const o=add(select,"option",String(s.id));o.value=String(all.indexOf(s));});
   if(!visible.includes(active))active=visible[0];
   if(active)select.value=String(all.indexOf(active));render();
 };
 const plot=(s)=>{
   const measure=el("measure").value;
   const d=rows(measure==="level"?s.levels:measure==="short"?s.short_growth:s.annual_growth);
   const coords=rows(measure==="level"?s.level_coordinates:measure==="short"?s.short_coordinates:s.annual_coordinates);
   const tag=measure==="level"?"Level":measure==="annual"?"Y/Y growth":rows(s.metrics)[0].frequency===12?"M/M growth":"Q/Q growth";
   const graph=document.querySelector(".plotly.html-widget");
   if(!graph||!window.Plotly)return;
   const byIndex=new Map(d.map(r=>[r.index,r.period]));
   const line=(field,name,color,dash)=>({x:coords.map(r=>r.index),y:coords.map(r=>r[field]),text:coords.map(r=>byIndex.get(r.index)||"Missing calendar period"),hovertemplate:"%{text}<br>%{y}<extra>"+name+"</extra>",name,type:"scatter",mode:"lines+markers",connectgaps:false,line:{color,dash}});
   const traces=[line("previous","Previous","#8754A1","dash"),line("current","Current","#087F8C","solid")];
   if(measure==="level"){
     const only=d.filter(r=>r.period_match==="current_only"&&r.current!==null);
     if(only.length)traces.push({x:only.map(r=>r.index),y:only.map(r=>r.current),text:only.map(r=>r.period),hovertemplate:"%{text}<br>%{y}<extra>Current-only coverage</extra>",name:"Current-only coverage",type:"scatter",mode:"markers",marker:{symbol:"triangle-up",size:11,color:"#087F8C"}});
   }
   const stride=Math.max(1,Math.ceil(d.length/9));
   const ticks=d.filter((r,i)=>i%stride===0||i===d.length-1);
   const xaxis={title:"Reference period",tickmode:"array",tickvals:ticks.map(r=>r.index),ticktext:ticks.map(r=>r.period),rangeslider:{visible:true}};
   const config={displaylogo:false,responsive:true};
   Plotly.react(graph,traces,{title:tag+" — Previous and Current",height:460,xaxis,yaxis:{title:measure==="level"?"Source units":"Percent"},legend:{orientation:"h"},margin:{t:65,b:80,l:80,r:25}},config);
   const valid=d.filter(r=>measure==="level"?r.in_window&&r.eligible_level&&r.revision_level!==null:r.eligible&&r.revision!==null);
   const y=valid.map(r=>measure==="level"?r.revision_level:r.revision);
   Plotly.react(el("revision"),[{x:valid.map(r=>r.index),y,customdata:valid.map(r=>r.period),textposition:"none",hovertemplate:"%{customdata}<br>%{y}<extra>Revision</extra>",type:"bar",marker:{color:y.map(v=>v<0?"#B86745":"#087F8C")}}],{title:tag+" — signed revisions",xaxis:{...xaxis,rangeslider:{visible:false}},yaxis:{title:measure==="level"?"Source units":"Percentage points"},shapes:measure==="level"&&s.max_revision?d.filter(r=>rows(s.max_revision.periods).includes(r.period)&&r.in_window&&r.eligible_level).map(r=>({type:"line",xref:"x",yref:"paper",x0:r.index,x1:r.index,y0:0,y1:1,line:{color:"#8754A1",dash:"dot",width:1.5}})):[],annotations:valid.length?[]:[{text:"No eligible revisions",xref:"paper",yref:"paper",x:.5,y:.5,showarrow:false}],margin:{t:55,b:65,l:80,r:25}},config);
 };
 const diagnostics=()=>{
   el("diagnostics").replaceChildren();if(!active)return;
   const m=el("diagnostic").value,d=active.diagnostics[m];
   if(!d){add(el("diagnostics"),"p",active.diagnostic_status[m]==="runner_failed"?"Diagnostic execution failed for this series and measure. No result set could be stored.":"No diagnostic results included for this series and measure. No test is run in the archive.");return;}
   add(el("diagnostics"),"p","Stored full-history diagnostic sample — "+active.id+" · "+m);
   kv(el("diagnostics"),d.sample);add(el("diagnostics"),"p",fmt(d.summary.overall));
   Object.entries(d.summary.details||{}).forEach(([k,v])=>{add(el("diagnostics"),"h5",label(k));add(el("diagnostics"),"p",fmt(v));});
   rows(d.summary.review).forEach(v=>add(el("diagnostics"),"p",fmt(v)));
   Object.values(d.results||{}).forEach(v=>{const detail=document.createElement("details");add(detail,"summary",fmt(v.method)+" — "+fmt(v.status));kv(detail,v);el("diagnostics").appendChild(detail);});
 };
 function render(){
   ["indicators","transitions","events"].forEach(k=>el(k).replaceChildren());
   el("position").textContent=active?(visible.indexOf(active)+1)+" / "+visible.length:"No matching series";
   el("prev").disabled=!active||visible.indexOf(active)===0;el("next").disabled=!active||visible.indexOf(active)===visible.length-1;
   if(!active){const graph=document.querySelector(".plotly.html-widget");if(window.Plotly){if(graph)Plotly.purge(graph);Plotly.purge(el("revision"));}diagnostics();return;}
   kv(el("indicators"),{series:active.id,frequency:freq(rows(active.metrics)[0].frequency),from:rows(active.metrics)[0].window_start,to:rows(active.metrics)[0].window_end});
   const metricRows=rows(active.indicators).map(m=>({...m,value:m.metric==="RMAR"?percent(m.value):m.value,unit:m.metric==="RMAR"?"%":m.unit}));
   cards(el("indicators"),metricRows.map(m=>[m.metric==="MAGR_short"?"Short MAGR":m.metric==="MAGR_annual"?"Annual MAGR":m.metric,m.value,m.unit]),true);
   const detail=add(el("indicators"),"details","");add(detail,"summary","Indicator samples and eligibility");table(detail,metricRows);
   const max=active.max_revision;if(max&&max.periods&&rows(max.periods).length)add(el("indicators"),"p","MaxAR reference periods: "+rows(max.periods).join(", "));
   table(el("transitions"),rows(active.transitions).map(m=>({...m,direction_share:percent(m.direction_share)})));
   table(el("events"),active.events,Object.keys(rows(active.events)[0]||{}).filter(k=>k!=="index"));
   plot(active);diagnostics();
 }
 select.addEventListener("change",()=>{active=all[Number(select.value)];render();});
 el("search").addEventListener("input",refreshOptions);
 ["prev","next"].forEach(k=>el(k).addEventListener("click",()=>{active=visible[visible.indexOf(active)+(k==="next"?1:-1)];select.value=String(all.indexOf(active));render();}));
 el("measure").addEventListener("change",()=>{if(active)plot(active);});
 el("diagnostic").addEventListener("change",diagnostics);
 refreshOptions();
};
window.addEventListener("load",init,{once:true});
})();
