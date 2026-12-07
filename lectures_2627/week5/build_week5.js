const path = require('node:path');
const pptxgen = require('pptxgenjs');
const { FONT_FAMILIES } = require('../../slides-common/js/blr_theme');
const { defineTemplateMasters, addBrandedTitleSlide, addSectionSlide, addFigureSlide } =
  require('../../slides-common/js/pptx_layout_primitives');
const { addConceptPanelsSlide } = require('../../slides-common/js/concept_panels');
const { addStudyOverviewSlide } = require('../../slides-common/js/course_builders');
const { addTeachingTableSlide } = require('../../slides-common/js/teaching_table');
const { writePresentation } = require('../../slides-common/js/write_presentation');
const { warnIfSlideHasOverlaps, warnIfSlideElementsOutOfBounds } = require('../week1/pptxgenjs_helpers/layout');
const results = require('./assets/epilepsy_results.json');
const { addAssignmentRecap } = require('./assignment_recap');
const { addHeartFailureSlides } = require('./heart_failure_slides');
const { addBritishDoctorsSlides } = require('./british_doctors_slides');

const pptx = new pptxgen();
pptx.layout = 'LAYOUT_WIDE';
pptx.author = 'Dr Douwe Postmus';
pptx.title = 'Beyond MLR | Week 5 | Modeling counts and rates';
pptx.subject = 'Poisson regression for hospital admissions, coronary death rates and repeated seizure counts';
pptx.lang = 'en-GB';
pptx.theme = { headFontFace: FONT_FAMILIES.sans, bodyFontFace: FONT_FAMILIES.sans, lang: 'en-GB' };
defineTemplateMasters(pptx);
const asset = name => path.join(__dirname, 'assets', name + '.png');

addBrandedTitleSlide(pptx, {
  courseLabel: 'BEYOND MULTIPLE LINEAR REGRESSION · WEEK 5',
  mainTitle: 'Modeling counts and rates',
  subtitle: 'Poisson regression for individual and repeated counts',
  figurePath: asset('opening'),
  figureCaption: 'POISSON DISTRIBUTION WITH MEAN 3',
});

addAssignmentRecap(pptx);

addSectionSlide(pptx, { sectionLabel: 'PART 1', sectionTitle: 'Poisson regression for event counts' });
addHeartFailureSlides(pptx);
addFigureSlide(pptx, { title: 'Time for Lab 9', assetPath: asset('lab9_asthma_break') });

addSectionSlide(pptx, { sectionLabel: 'PART 2', sectionTitle: 'Comparing rates with unequal follow-up' });
addBritishDoctorsSlides(pptx);
addFigureSlide(pptx, { title: 'Time for Lab 10', assetPath: asset('lab10_football_break') });

addSectionSlide(pptx, { sectionLabel: 'PART 3', sectionTitle: 'Random intercepts for repeated counts' });

addStudyOverviewSlide(pptx, {
  title: 'The epilepsy trial',
  studyTitle: 'STUDY DESIGN AND DATA',
  bullets: [
    'Baseline counts covered eight weeks.',
    `The ${results.patients} patients were randomly assigned to progabide or placebo.`,
    'Seizures were counted in four consecutive two-week periods on the assigned treatment.',
    'Thall and Vail (1990), MASS::epil.',
  ],
  question: [
    'How do seizure rates change over the four follow-up periods in the progabide and placebo groups, after accounting for baseline seizure frequency?',
    'How much do rates vary among patients on the same treatment with the same baseline frequency?',
  ],
  questionHeight: 3.10,
  assetPath: asset('epilepsy_study'),
});

addFigureSlide(pptx, {
  title: 'Exploratory data analysis of seizure counts',
  assetPath: asset('patient_counts'),
  caption: 'Thin lines show six randomly selected patients per arm. Thick lines show means for all 28 placebo and 31 progabide patients. The vertical axis uses log(count + 1) spacing.',
  captionHeight: .76, captionFontSize: 17, captionMinFontSize: 17,
});

addConceptPanelsSlide(pptx, {
  title: 'Model specification for repeated seizure counts',
  intro: 'Tᵢ = 1 for progabide (0 for placebo). Bᵢ is centered log baseline count. Period 1 has γ₁ = 0.',
  introHeight: .54,
  panels: [
    { title: 'ON THE LOG SCALE', blocks: [
      { image: asset('log_rate'), h: .52 },
      { text: 'The same bᵢ is added to patient i’s log rate in all four periods.', fontSize: 20 },
      { image: asset('patient_distribution'), h: .44 },
      { text: 'These shifts vary around zero across patients.', fontSize: 19 },
    ] },
    { title: 'ON THE RATE SCALE', blocks: [
      { image: asset('rate_product'), h: .52 },
      { text: 'The factor exp(bᵢ) multiplies the rate in each period.', fontSize: 20 },
      { image: asset('count_distribution'), h: .44 },
      { text: 'λᵢⱼ is the expected number of seizures for patient i in two-week period j.', fontSize: 19 },
    ] },
  ],
  takeawayTitle: 'TIME AS A FACTOR',
  takeaway: 'As in Week 4, we treat time as a factor so each follow-up period can have its own mean. Here, we use a Poisson mixed model because the outcome is the number of seizures in each period.',
  takeawayHeight: 1.28,
});

const fitted = results.patient_intercept;
const interaction = results.treatment_period;
const number = value => value.toFixed(3).replace('-', '−');

addConceptPanelsSlide(pptx, {
  title: 'Fitted seizure trajectories by treatment',
  panels: [
    { weight: 1.6, blocks: [
      { image: asset('fitted_seizure_trajectories'), h: 3.33 },
      { text: 'Fitted means from the interaction model at Bᵢ = 0 and bᵢ = 0.', fontSize: 17, muted: true },
    ] },
    { title: 'TREATMENT × PERIOD', blocks: [
      { text: 'The interaction model estimates one rate ratio per period.', fontSize: 19 },
      { text: `Likelihood-ratio test\nχ²(${interaction.df}) = ${interaction.statistic.toFixed(2)}, p = ${interaction.p.toFixed(2)}`, fontSize: 19, bold: true },
      { text: 'The data give little evidence that the rate ratio changes over time.', fontSize: 19 },
      { text: `Common rate ratio ${fitted.ratio.toFixed(2)}\n95% CI ${fitted.lower.toFixed(2)} to ${fitted.upper.toFixed(2)}`, fontSize: 19, bold: true },
    ] },
  ],
  takeawayTitle: 'BETWEEN-PATIENT VARIATION IN THE COMMON-RATIO MODEL',
  takeaway: `The patient-intercept SD is ${number(results.sd_patient)}. One SD higher corresponds to a ${Math.round(100 * Math.expm1(results.sd_patient))}% higher seizure rate at the same treatment, period and baseline seizure frequency.`,
  takeawayHeight: 1.28,
});

addTeachingTableSlide(pptx, {
  title: 'Treatment estimates with and without a patient random intercept',
  intro: `Both models estimate a common treatment rate ratio from the same ${results.observations} counts, adjusting for baseline seizure frequency and follow-up period.`,
  introHeight: .70,
  columns: [
    { label: 'Model for the four counts per patient', weight: 2.75 },
    { label: 'Rate ratio', weight: .92, align: 'center' },
    { label: '95% CI for ratio', weight: 1.45, align: 'center' },
    { label: 'SE of log rate ratio', weight: 1.55, align: 'center' },
  ],
  rows: [
    ['Patient random intercept', results.patient_intercept],
    ['Independent counts', results.independent],
  ].map(([label, fit]) => [label, fit.ratio.toFixed(2),
    `${fit.lower.toFixed(2)} to ${fit.upper.toFixed(2)}`, fit.se.toFixed(3)]),
  tableOptions: { headerFontSize: 17, headerHeight: .70 },
  footnote: `Treating the counts as independent reduces the estimated SE from ${number(fitted.se)} to ${number(results.independent.se)} and overstates the precision of the treatment comparison.`,
  footnoteHeight: .63, footnoteFontSize: 18,
  takeaway: `In Week 3, treatment was assigned to centers. Here it was assigned to ${results.patients} patients. Repeated counts help estimate each patient’s rate, while the treatment comparison comes from differences between patients.`,
  takeawayHeight: 1.35,
});

addSectionSlide(pptx, { sectionTitle: 'Final assignment' });

addConceptPanelsSlide(pptx, {
  title: 'Final assignment · Suturing practice and skill retention',
  intro: 'Everyone submits the final assignment. It is the only assignment for Week 5.',
  panels: [
    { title: 'THE SUTURING STUDY', blocks: [
      { text: 'Students practised suturing in a single\nintensive session or in shorter sessions\nspread over time.', fontSize: 20 },
      { text: 'How did mean completion time differ immediately after training? How did the difference change over the next eight weeks?', fontSize: 20 },
    ] },
    { title: 'YOUR REPORT', blocks: [
      { text: 'At the top of your report, write\n“I require a grade: yes” or\n“I require a grade: no”.', fontSize: 20 },
      { text: 'Use a mixed-effects model. Write a\n600–800-word extended abstract.\nSubmit your Quarto source file (.qmd)\nand your rendered HTML report.', fontSize: 20 },
    ] },
  ],
  takeawayTitle: 'SUBMISSION DEADLINE',
  takeaway: 'Sunday 3 January 2027 at 23:59 CET. You are welcome to submit before the Christmas break.',
  takeawayHeight: 1.10,
});
addSectionSlide(pptx, { sectionLabel: 'The End', sectionTitle: 'Questions' });

pptx._slides.forEach((slide, index) => {
  slide.addNotes('');
  // The branded cover intentionally layers its plot over the colored background.
  if (index > 0) warnIfSlideHasOverlaps(slide, pptx, { ignoreLines: true });
  warnIfSlideElementsOutOfBounds(slide, pptx);
});
writePresentation(pptx, path.join(__dirname, 'Beyond_MLR_Week_5.pptx'))
  .then(() => console.log(`Built Week 5 with ${pptx._slides.length} slides.`))
  .catch(error => { console.error(error); process.exitCode = 1; });
