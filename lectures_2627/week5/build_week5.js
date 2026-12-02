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
const { addHeartFailureSlides } = require('./heart_failure_slides');
const { addBritishDoctorsSlides } = require('./british_doctors_slides');
const { addRecapQuizSlides } = require('./recap_quiz');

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

addSectionSlide(pptx, {
  sectionLabel: 'Week 4 assignment recap and feedback',
  sectionTitle: 'Weight gain in early childhood',
});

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
    'How do seizure rates compare between progabide and placebo after adjustment for baseline seizure frequency?',
    'How much do rates vary among patients on the same treatment with the same baseline frequency?',
  ],
  questionHeight: 2.75,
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
  intro: 'Tᵢ = 1 for progabide and 0 for placebo. Bᵢ is the centered log baseline count. γⱼ is the period effect (γ₁ = 0).',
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
      { text: 'The first factor gives the rate for bᵢ = 0. Patient i’s rate is exp(bᵢ) times as high in every period.', fontSize: 20 },
      { image: asset('count_distribution'), h: .44 },
      { text: 'λᵢⱼ is the expected number of seizures for patient i in two-week period j.', fontSize: 19 },
    ] },
  ],
});

const fixedLabels = {
  '(Intercept)': 'Intercept',
  trtprogabide: 'Progabide vs placebo',
  lbase: 'Centered log baseline count',
  period2: 'Period 2 vs 1',
  period3: 'Period 3 vs 1',
  period4: 'Period 4 vs 1',
};
const fitted = results.patient_intercept;
const number = value => value.toFixed(3).replace('-', '−');
const numericColumn = (label, weight = 1) => ({ label, weight, align: 'center' });
const tableStyle = { fontSize: 17, headerFontSize: 16, cellPaddingY: .02, cellPaddingX: .07,
  headerHeight: .40, firstColumnBold: false };

addConceptPanelsSlide(pptx, {
  title: 'Results of the random-intercept Poisson model',
  panels: [
    { title: 'FIXED EFFECTS ON THE LOG SCALE', weight: 1.35, blocks: [
      { h: 2.75, table: { ...tableStyle,
        columns: [{ label: 'Term', weight: 3.2 }, numericColumn('Estimate', 1.18), numericColumn('SE', .82), numericColumn('p-value')],
        rows: results.fixed_effects.map(row => [fixedLabels[row.term], number(row.estimate), number(row.se),
          row.p < .001 ? '< .001' : number(row.p)]),
      } },
      { text: `The rate ratio is ${fitted.ratio.toFixed(2)} (95% CI ${fitted.lower.toFixed(2)} to ${fitted.upper.toFixed(2)}). The estimated rate is ${Math.round(100 * (1 - fitted.ratio))}% lower with progabide.`, fontSize: 18 },
    ] },
    { title: 'BETWEEN-PATIENT VARIATION', blocks: [
      { h: .95, table: { ...tableStyle,
        columns: [{ label: 'Random effect', weight: 1.8 }, numericColumn('Variance'), numericColumn('SD')],
        rows: [['Patient intercept', number(results.sd_patient ** 2), number(results.sd_patient)]],
      } },
      { text: `exp(${number(results.sd_patient)}) = ${Math.exp(results.sd_patient).toFixed(2)}`, fontSize: 23, bold: true },
      { text: `One SD higher random intercept → ${Math.round(100 * Math.expm1(results.sd_patient))}% higher expected seizure rate.`, fontSize: 20 },
      { text: 'Same treatment, baseline count and follow-up period.', fontSize: 17, muted: true },
    ] },
  ],
  takeaway: `The SE of the treatment coefficient is ${number(fitted.se)}. Would it rise or fall if we treated each patient’s four counts as independent?`,
  takeawayHeight: .96,
});

addTeachingTableSlide(pptx, {
  title: 'Treatment estimates with and without a patient random intercept',
  intro: `Both Poisson models use the same ${results.observations} counts and adjust for baseline seizure frequency and follow-up period.`,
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

addSectionSlide(pptx, { sectionLabel: 'WEEKS 1–4', sectionTitle: 'Course recap quiz' });
addRecapQuizSlides(pptx);

addSectionSlide(pptx, { sectionTitle: 'Final assignment' });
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
