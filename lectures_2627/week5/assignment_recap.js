const path = require('node:path');
const { addConceptPanelsSlide } = require('../../slides-common/js/concept_panels');
const { addFigureSlide } = require('../../slides-common/js/pptx_layout_primitives');
const { COLORS } = require('../../slides-common/js/blr_theme');
const { codeToRuns } = require('../week1/pptxgenjs_helpers/code');
const results = require('./assets/assignment4_results.json');

const asset = name => path.join(__dirname, 'assets', 'assignment4_' + name + '.png');

function addAssignmentRecap(pptx) {
  addConceptPanelsSlide(pptx, {
    title: 'Assignment 4 · Weight gain in early childhood',
    intro: 'The clinic recorded 1,572 weights from 568 children. Each child attended one to five visits.',
    panels: [
      { weight: 1.36, blocks: [
        { image: asset('observed'), h: 2.85 },
        { text: 'Green lines join visits for 16 children per group. The dark curves use all visits.', fontSize: 17 },
      ] },
      { title: 'RESEARCH QUESTIONS', blocks: [
        { text: 'How does average weight change with age?', fontSize: 20 },
        { text: 'How does the mean weight gap\nbetween boys and girls change with age?', fontSize: 20 },
        { text: 'Visits cluster around 2, 8, 12 and 28 months, with few between 18 and 26 months.', fontSize: 18 },
      ] },
    ],
    takeawayTitle: 'FROM THE SUBMISSIONS',
    takeaway: 'You recognized that children gained weight fastest in infancy and more slowly at later ages.',
    takeawayHeight: 1.05,
  });

  addFigureSlide(pptx, {
    title: 'Choosing the shape of the mean growth curve',
    assetPath: asset('residuals'),
    caption: 'Each model includes a child-specific intercept. The dark line smooths the residuals. Use maximum likelihood to compare the age terms by AIC.',
    captionFontSize: 17, captionMinFontSize: 17, captionHeight: .68,
    takeawayTitle: 'FROM THE SUBMISSIONS',
    takeaway: 'You all compared growth curves. Most chose a quadratic curve, and some explored a cubic. Explain what changed in the residuals. The quadratic still underpredicts weight around 8 months. The cubic brings the residual trend closer to zero.',
    takeawayHeight: 1.50,
  });

  addConceptPanelsSlide(pptx, {
    title: 'Model-fitting messages in the growth analysis',
    panels: [
      { title: 'GRADIENT WARNING AFTER FITTING', blocks: [
        { text: 'Several reports showed a gradient warning when age was measured in months.', fontSize: 21, h: 1.12 },
        { text: 'Keep age centred at 12 months.\nRefit the same model using years\nor six-month units.', fontSize: 20, h: 1.25 },
        { text: 'Inspect summary(model) to see whether the warning clears.', fontSize: 20 },
      ] },
      { title: 'TOO MANY RANDOM EFFECTS', blocks: [
        { text: 'The model gave each of the 568 children a random intercept, slope and curvature.', fontSize: 20, h: 1.01 },
        { text: 'lmer() stopped at its initial check because the model specified 1,704 random effects for 1,572 observations.', fontSize: 20, h: 1.35 },
        { text: 'We can keep a cubic mean curve and let just the intercept and linear slope vary across children.', fontSize: 20 },
      ] },
    ],
    takeaway: 'For a gradient warning, try a different age unit and check the refit. When R stops because there are too many random effects, reconsider which features of the curve can vary between children.',
    takeawayHeight: 1.13,
  });

  const last = results.gaps[results.gaps.length - 1];
  addConceptPanelsSlide(pptx, {
    title: 'The boy–girl weight difference across age',
    panels: [
      { weight: 1.48, title: 'MEAN DIFFERENCES AND 95% CONFIDENCE INTERVALS', blocks: [
        { image: asset('gaps'), h: 3.57 },
      ] },
      { title: 'CHANGE IN THE GAP', blocks: [
        { text: 'Compare a constant gap with a model that adds all three gender-by-age interactions.', fontSize: 21 },
        { text: `χ²(${results.df}) = ${results.statistic.toFixed(2)}, p < .001`, fontSize: 23, bold: true },
        { text: 'The joint test shows the gap changes with age. Each interval estimates the gap at one age.', fontSize: 20 },
      ] },
    ],
    takeawayTitle: 'FROM THE SUBMISSIONS',
    takeaway: 'Most reports identified the same pattern. Among the four ages, the gap was largest at 12 months. By 28 months it was smaller and less precisely estimated.',
    takeawayHeight: 1.24,
  });

  const code = [
    'ages <- c(2, 8, 12, 28)',
    'ages_6m <- (ages - 12) / 6',
    'gender_means <- emmeans(',
    '  model_interaction, ~ Gender | age_6m,',
    '  at = list(age_6m = ages_6m),',
    '  lmer.df = "satterthwaite")',
    'pairs(gender_means,',
    '      infer = c(TRUE, TRUE))',
  ].join('\n');
  // Use the course colours on the white card and keep the code editable in PowerPoint.
  const runs = codeToRuns(code, 'r').map(({ text, options }) => ({
    text, options: { ...options, fontSize: 18,
      color: options.color === 'FFFFFF' ? COLORS.text : COLORS.primary },
  }));
  addConceptPanelsSlide(pptx, {
    title: 'Reporting age-specific differences in R',
    intro: 'In this model, age_6m = (Age − 12) / 6. The Gender factor levels are Boy, then Girl.',
    panels: [
      { weight: 1.15, title: 'ESTIMATE BOYS MINUS GIRLS AT EACH AGE', blocks: [
        { text: runs, h: 2.80 },
      ] },
      { title: 'AGE VALUES FOR EMMEANS()', blocks: [
        { text: 'Supplying age and age squared as separate lists made emmeans() average over several squared ages at each age.', fontSize: 17 },
        { text: 'Use I(age_6m^2) and I(age_6m^3) in the model formula. Supply only age_6m in at. Each age then gets its own square and cube.', fontSize: 17 },
        { text: `At 28 months, boys weighed an estimated ${Math.round(last.estimate)} g more on average (95% CI ${Math.round(last['lower.CL'])} to ${Math.round(last['upper.CL'])} g).`, fontSize: 17 },
      ] },
    ],
    takeawayTitle: 'FROM THE SUBMISSIONS',
    takeaway: 'Some reports omitted confidence intervals for the boy–girl differences. The first TRUE requests 95% confidence intervals. The second requests a test of zero difference at each age.',
    takeawayHeight: 1.20,
  });
}

module.exports = { addAssignmentRecap };
