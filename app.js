"use strict";
const steps = [
  ["Research question","Whose outcome do you want to study?","Describe one target effect. Population weights determine how much each observation contributes to the average."],
  ["Measurement","Can you date exposure and measure the outcome consistently?","Distinguish the announcement from the date people could first respond. Check who enters the sample and the outcome denominator."],
  ["Adoption timing","When do your target units start treatment?","Consider the full population in your research question. A staggered event study starts with a single cohort-year comparison."],
  ["Eligible controls","Who can supply the untreated change?","Work through one cohort at one horizon. Check both endpoints for the treated units. Later adopters can serve as controls only while they are unaffected by anticipation."],
  ["Parallel trends","Why would the groups have shared an untreated trend?","Use institutional evidence and earlier outcomes to assess this claim on your chosen outcome scale. A difference in baseline levels alone does not require adjustment."],
  ["Estimation plan","Your estimator and study brief","Review the comparison, assumptions and sources of uncertainty before reporting an estimate."]
];
const fields = [
  [["policy","Policy or exposure"],["target","Target population and weighting"],["outcome","Outcome and units"],["horizon","Horizon of interest"]],
  [["measurement","Timing, outcome definition and sample coverage",["Comparable across groups and time","Unresolved timing or measurement problem"]]],
  [["timing","Exposure among the target units",["One common start, sustained exposure","Several start dates, sustained exposure","Treatment reverses or the question concerns dose"]]],
  [["cohort","Target cohort"],["baseline","Baseline year","year"],["end","Outcome year","year"],["controls","Chosen control group"],["support","Availability at this horizon",["Treated outcomes and eligible controls at both dates","Treated outcomes missing","No eligible untreated controls"]]],
  [["reason","Economic argument and main threat","area"],["trends","Which claim can you defend?",["Parallel trends without adjustment","Parallel trends conditional on pre-treatment characteristics","No credible comparison yet"]],["cov","Pre-treatment covariates and measurement date"],["overlap","Comparable controls for the treated profiles?",["Credible overlap","Weak or unassessed overlap"]]]
];
const flat = fields.flat();
const opts = (key,n) => flat.find(f=>f[0]===key)[2][n];
const baseExample = {policy:"Medicaid eligibility expansion",target:"Adults aged 20–64 in expansion counties, weighted by 2013 adult population",outcome:"Annual deaths per 100,000 adults aged 20–64",measurement:opts("measurement",0),reason:"Assess whether regional mortality shocks differed across expansion and comparison states. Check earlier county mortality trends."};
const examples = {
  A:{...baseExample,horizon:"Calendar year of expansion",timing:opts("timing",0),cohort:"2014 expansion states",baseline:"2013",end:"2014",controls:"1,222 counties in states unexpanded through 2019",support:opts("support",0),trends:opts("trends",0)},
  BC:{...baseExample,reason:"Local labor-market recovery could influence expansion decisions and mortality trends. Compare counties with similar pre-expansion economic and demographic profiles, and assess earlier trends and regional shocks.",horizon:"Two years after expansion across eligible cohorts",timing:opts("timing",1),cohort:"2015 expansion states",baseline:"2014",end:"2017",controls:"1,362 counties untreated through 2017",support:opts("support",0),trends:opts("trends",1),cov:"2014 demographics, unemployment, poverty and median income for the 2015 cohort",overlap:opts("overlap",0)},
  stop:{...baseExample,horizon:"Two years after expansion",timing:opts("timing",0),cohort:"2019 expansion states",baseline:"2018",end:"2021",controls:"Check for unexposed counties through 2021",support:opts("support",1),trends:opts("trends",2)}
};
const storageKey="did-fieldguide-study-v1";
let study={};
try { study=JSON.parse(localStorage.getItem(storageKey)) || {}; } catch {}
let mode="", step=0;
const card=document.querySelector("#card"), nav=document.querySelector("#nav");
const esc=value=>String(value??"").replace(/[&<>"']/g,c=>({"&":"&amp;","<":"&lt;",">":"&gt;",'"':"&quot;","'":"&#39;"}[c]));
function shown(field){return !["cov","overlap"].includes(field[0]) || study.trends===opts("trends",1);}
function fieldHTML([key,label,type]){
  const value=esc(study[key]);
  let control;
  if(Array.isArray(type)){
    control='<select id="'+key+'"><option value="">Choose an answer…</option>'+type.map(s=>'<option '+(s===study[key]?'selected':'')+'>'+esc(s)+'</option>').join("")+'</select>';
  } else if(type==="area") control='<textarea id="'+key+'">'+value+'</textarea>';
  else control='<input id="'+key+'" type="'+(type==="year"?"number":"text")+'" value="'+value+'">';
  return '<label for="'+key+'">'+label+'</label>'+control;
}
function route(){
  if(study.timing===opts("timing",2)) return ["Outside this guide","This workflow covers sustained binary treatment. Define a comparison suited to reversals or dose changes."];
  if(study.measurement===opts("measurement",1)) return ["Revisit measurement","Resolve timing, outcome definition and sample coverage before choosing an estimator."];
  if(study.baseline && study.end && Number(study.baseline)>=Number(study.end)) return ["Check comparison dates","For the post-treatment effect, the baseline must precede the outcome year."];
  if(study.support===opts("support",1)) return ["Horizon unsupported","Find the last observed outcome year or redefine the target cohorts. Record the revised question."];
  if(study.support===opts("support",2)) return ["Controls unavailable","Seek an eligible comparison or shorten the horizon. An estimator cannot supply the missing untreated trend."];
  if(study.trends===opts("trends",2)) return ["Revisit the comparison","Identify a defensible control trend or narrow the target population."];
  if(study.trends===opts("trends",1) && study.overlap===opts("overlap",1)) return ["Check overlap","Inspect treated profiles and control weights. If support is inadequate, reconsider the controls or target."];
  const missing=flat.filter(shown).filter(f=>!String(study[f[0]]??"").trim());
  if(missing.length) return ["Complete your comparison","Still needed: "+missing.map(f=>f[1]).join(", ")+"."]; 
  const sheet=study.timing===opts("timing",0)?"A":"B";
  const adjust=study.trends===opts("trends",1);
  const design=sheet==="A"?"Compare changes from four group-year means. With multiple years, repeat the comparison against a common baseline.":"Estimate cohort-year effects using eligible controls. Aggregate at each event time using the target population weights and report which cohorts contribute.";
  return ["Sheet "+sheet+(adjust?" + C":""),design+(adjust?" Within each comparison, adjust for pre-exposure covariates. Check overlap and compare regression adjustment, inverse probability weighting and doubly robust estimates.":""),sheet+(adjust?"C":"")];
}
function medicaidContext(i) {
  if (mode !== "BC") return "";
  if (i === 3) return `<section class="worked"><h3>Who stayed untreated from 2014 through 2017?</h3>
    <p>For the 171 counties in the 2015 cohort, keep the same controls at both dates. The <strong>140</strong> sample counties whose states expanded in 2019 can contribute if anticipation had no effect through 2017. Another <strong>1,222</strong> counties were still untreated at the end of 2019.</p>
    <p><strong>140 + 1,222 = 1,362 eligible controls.</strong> Exclude the 2014 adopters, already exposed at baseline, and the 2016 adopters, exposed by the outcome year.</p></section>`;
  if (i === 4) return `<section class="worked"><h3>Why add Sheet C for this comparison?</h3>
    <p>If local labor-market recovery influenced both expansion decisions and changes in mortality, the untreated trend could differ across groups. The worked example assumes that comparable counties would have shared that trend after accounting for their 2014 demographics, unemployment, poverty and median income.</p>
    <p><strong>Check overlap.</strong> In a population-weighted model of expansion, only <strong>0.06%</strong> of the 2015 cohort’s adult population had a fitted probability above the highest score among its eligible controls. Inspect how densely controls cover treated profiles within that range. Earlier trends and regional shocks still matter when judging parallel trends.</p></section>`;
  return "";
}

function medicaidYearTwo() {
  return `<section class="worked"><h3>How the three cohorts give a year-two estimate</h3>
    <p>For each cohort, compare mortality in the year before expansion with mortality two years after adoption, then apply the doubly robust adjustment. Weight each adjusted effect by the cohort’s share of the 2013 adult population among the three observed at year two.</p>
    <table class="effects"><caption>Adjusted effects and contributions in deaths per 100,000 adults</caption>
    <thead><tr><th scope="col">Cohort</th><th scope="col">Outcome year</th><th scope="col">Effect</th><th scope="col">Weight</th><th scope="col">Contribution</th></tr></thead>
    <tbody><tr><th scope="row">2014</th><td>2016</td><td>−4.96</td><td>84.71%</td><td>−4.205</td></tr>
    <tr><th scope="row">2015</th><td>2017</td><td>+17.68</td><td>11.95%</td><td>+2.112</td></tr>
    <tr><th scope="row">2016</th><td>2018</td><td>−18.92</td><td>3.34%</td><td>−0.632</td></tr></tbody></table>
    <p>The 2015 cohort contributes 0.119475 × 17.6773 ≈ +2.112. The 2014 cohort carries most of the weight. Summing the contributions at full precision gives <strong>−2.73 deaths per 100,000 adults</strong> (pointwise 95% CI −13.18 to +7.73, county-clustered).</p>
    <p>The 2019 cohort would need outcomes in 2021. The panel ends in 2019.</p></section>`;
}
function brief(){
  const [title,detail,code]=route();
  let links="";
  if(code){
    const link=(text,url)=>'<a href="'+url+'">'+text+'</a>';
    links='<p class="links">'+[...code].map(c=>link("Read Sheet "+c,"resources/did-practitioner-guide.pdf#page="+({A:2,B:4,C:6}[c]))).join("")+
      link("Medicaid replication script","resources/check-sheet-"+({A:"a",B:"b",AC:"c",BC:"bc"}[code])+".R")+"</p>";
  }
  let example="";
  if(mode && code && Object.entries(examples[mode]).every(([k,v])=>study[k]===v)){
    if(mode === "BC") example = medicaidYearTwo();
    if(mode === "A") example = '<p class="note">The 2014 expansion-year estimate is −2.56 deaths per 100,000 adults.</p>';
  }
  return '<div class="note '+(code?'':'alert')+'"><strong>'+esc(title)+'</strong><br>'+esc(detail)+'</div>'+(code?estimationPlan(code):'')+example+links+'<h3>Study record</h3>'+flat.filter(shown).filter(f=>study[f[0]]).map(f=>'<p><strong>'+esc(f[1])+'</strong><br>'+esc(study[f[0]])+'</p>').join("")+
    (code?'<p class="note">For inference, specify which units share shocks and justify the clustering level. Report intervals alongside point estimates.</p>':'');
}
function navigate(i,focus=true){
  step=i;
  nav.innerHTML=steps.map(([name],j)=>'<button data-step="'+j+'" '+(j===i?'aria-current="step"':'')+'>'+String(j+1).padStart(2,"0")+' · '+name+'</button>').join("");
  const record=mode?'Worked Medicaid example':'Your study';
  card.innerHTML='<p class="step">'+record+' · '+(i+1)+' of 6</p><h2 tabindex="-1">'+steps[i][1]+'</h2><p>'+steps[i][2]+'</p>'+
    (i===5?brief():medicaidContext(i)+fields[i].filter(shown).map(fieldHTML).join(""))+
    '<div class="actions">'+(i?'<button class="secondary" id="back">Back</button>':'<small>Draft saved in this browser when storage is available.</small>')+
    (i===5?'<button class="primary" id="print">Print / save PDF</button>':'<button class="primary" id="next">'+(i===4?'View estimation plan':'Continue')+' →</button>')+
    (mode?'<button class="secondary" id="restore">Return to my study</button>':'')+'</div>';
  if(focus)card.querySelector("h2").focus();
}
function update(event){
  const key=event.target.id;
  if(!flat.some(f=>f[0]===key))return;
  study[key]=event.target.value;
  if(!mode){try{localStorage.setItem(storageKey,JSON.stringify(study));}catch{}}
  if(key==="trends"){navigate(step,false);document.getElementById("trends").focus();}
}
let myStudy;
card.addEventListener("input",update);
card.addEventListener("click",e=>{
  if(e.target.id==="download-analysis"){
    const code=route()[2];
    if(code){
      const url=URL.createObjectURL(new Blob([estimationScript(code)],{type:"text/plain"}));
      const link=document.createElement("a");
      link.href=url;link.download="estimate.R";link.click();
      setTimeout(()=>URL.revokeObjectURL(url),1000);
    }
  }
  if(e.target.id==="next")navigate(step+1);
  if(e.target.id==="back")navigate(step-1);
  if(e.target.id==="print")window.print();
  if(e.target.id==="restore"){study=myStudy;mode="";navigate(0);}
});
nav.addEventListener("click",e=>{if(e.target.dataset.step!==undefined)navigate(Number(e.target.dataset.step));});
document.querySelector("#load").onclick=()=>{
  const key=document.querySelector("#example").value;
  if(!key)return;
  if(!mode)myStudy=study;
  mode=key;study={...examples[key]};navigate(0);
};
navigate(0,false);
