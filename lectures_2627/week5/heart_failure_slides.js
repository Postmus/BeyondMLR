const path = require('node:path');
const { addAssetFrame, addBase, addFigureSlide, addFooter, addSlideTitle, getSlots } =
  require('../../slides-common/js/pptx_layout_primitives');
const { addConceptPanelsSlide } = require('../../slides-common/js/concept_panels');
const { addStudyOverviewSlide } = require('../../slides-common/js/course_builders');
const { addTeachingTable, addTeachingTableSlide } = require('../../slides-common/js/teaching_table');
const data = require('./assets/heart_failure_results.json');

const format = (value, digits = 2) => value.toFixed(digits).replace('-', '−');
const interval = row => format(row.lower) + ' to ' + format(row.upper);
const numeric = (label, weight = 1) => ({ label, weight, align: 'center' });
const text = (value, fontSize = 20) => ({ text: value, fontSize });
const equation = value => ({ text: value, fontSize: 24, bold: true });
function table(columns, rows, h) {
  return { h, table: { columns, rows, firstColumnBold: false, headerHeight: .48,
    headerFontSize: 16, fontSize: 18, cellPaddingY: .03, cellPaddingX: .07 } };
}

function addHeartFailureSlides(pptx) {
  function figure(title, name, caption) {
    addFigureSlide(pptx, { title, assetPath: path.join(__dirname, 'assets', name + '.png'),
      caption, captionHeight: .75, captionFontSize: 17, captionMinFontSize: 17 });
  }
  addStudyOverviewSlide(pptx, {
    title: 'Heart failure admissions during one year',
    studyTitle: 'PATIENTS AND MEASUREMENTS',
    bullets: [
      `The dataset covers ${data.n.toLocaleString('en-GB')} patients, with one year of follow-up per patient.`,
      'For each patient, the data include age, comorbidity status and the number of hospital admissions for heart failure.',
    ],
    question: [
      'At the same age, how does the expected number of admissions differ between patients with and without comorbidity?',
      'How does the expected number of admissions change with age at the same comorbidity status?',
    ],
    questionHeight: 2.75,
    assetPath: path.join(__dirname, 'assets', 'heart_failure_study.png'),
  });

  const distributionSlide = pptx.addSlide();
  addBase(distributionSlide);
  addSlideTitle(distributionSlide, 'Distribution of annual admissions');
  const { visual, text: summarySlot } = getSlots({ reverse: true, textFraction: .32 });
  addAssetFrame(distributionSlide, { box: visual, assetPath: path.join(__dirname, 'assets', 'admission_counts.png') });
  const summaryHeight = 2.2;
  addTeachingTable(distributionSlide, {
    box: { ...summarySlot, y: summarySlot.y + (summarySlot.h - summaryHeight) / 2, h: summaryHeight },
    columns: [{ label: 'Statistic', weight: 2.65 }, numeric('Value')],
    cellPaddingX: .14,
    rows: [
      ['Mean', format(data.admissions_summary.mean)],
      ['Sample variance', format(data.admissions_summary.variance)],
    ],
  });
  addFooter(distributionSlide);

  const lambda = format(data.admissions_summary.mean, 3);
  const fittedZeroPercent = format(100 * data.admissions_summary.fitted_zero, 1);
  const observedZeroPercent = format(100 * data.admissions_summary.observed_zero, 1);
  addConceptPanelsSlide(pptx, {
    title: 'The Poisson distribution and its rate parameter',
    panels: [
      { title: 'POISSON MODEL FOR EVENT COUNTS', blocks: [
        text('The event rate λ is the average number of events per unit of time.'),
        text('Let Y count a patient’s heart failure admissions over one year. The Poisson model uses the same annual rate for all patients.'),
        equation('Y ∼ Poisson(λ)'),
        equation('E(Y) = Var(Y) = λ'),
        equation('P(Y = k) = exp(−λ) λᵏ / k!'),
        text('for k = 0, 1, 2, …'),
      ] },
      { title: 'FITTED MODEL FOR ALL PATIENTS', blocks: [
        text(`We estimate λ by averaging the number of admissions in one year across all ${data.n.toLocaleString('en-GB')} patients.`),
        table([{ label: 'Quantity', weight: 2.4 }, numeric('Value')], [
          ['Estimate of λ', lambda],
          ['Fitted variance', lambda],
          ['Sample variance', format(data.admissions_summary.variance)],
        ], 1.95),
        text('Setting k = 0 gives the fitted probability of zero admissions in one year.'),
        equation(`P(Y = 0) = exp(−${lambda}) ≈ ${fittedZeroPercent}%`),
      ] },
    ],
  });

  figure('Observed and fitted admission distributions', 'admissions_poisson_fit',
    `Zero admissions occurred in ${observedZeroPercent}% of patients. The fitted Poisson model predicts ${fittedZeroPercent}%.`);

  figure('Observed mean admissions by age and comorbidity', 'admissions_by_age',
    'Mean admissions rise with age in both groups. Within each age band, patients with comorbidity have more admissions on average.');

  addConceptPanelsSlide(pptx, {
    title: 'Poisson regression for annual admissions',
    panels: [
      { title: 'THE COUNT FOR PATIENT i', blocks: [
        equation('Yᵢ | Aᵢ, Cᵢ ∼ Poisson(λᵢ)'),
        text('λᵢ is the expected number of admissions in one year for a patient with this age and comorbidity status.'),
        text('At these predictor values, the variance also equals λᵢ. We assume counts from different patients are independent.'),
      ] },
      { title: 'THE EXPECTED COUNT', blocks: [
        equation('log(λᵢ) = β₀ + β₁Aᵢ + β₂Cᵢ'),
        text('Aᵢ = (age − 65) / 10 measures age in decades from 65. It equals 0 at age 65 and 1 at age 75.'),
        text('Cᵢ records comorbidity status. It equals 0 for a patient without comorbidity and 1 for a patient with comorbidity.'),
      ] },
    ],
  });

  addTeachingTableSlide(pptx, {
    title: 'Interpreting the admission rate ratios',
    intro: 'λᵢ = exp(β₀) × exp(β₁Aᵢ) × exp(β₂Cᵢ)',
    columns: [{ label: 'Patient profile', weight: 2.2 }, numeric('Expected annual admissions', 2),
      numeric('Rate ratio vs reference', 1.65)],
    rows: [
      ['Age 65, without comorbidity (reference)', 'exp(β₀)', '1'],
      ['Age 65, with comorbidity', 'exp(β₀) × exp(β₂)', 'exp(β₂)'],
      ['Age 75, without comorbidity', 'exp(β₀) × exp(β₁)', 'exp(β₁)'],
    ],
    tableOptions: { firstColumnBold: false, headerHeight: .65, headerFontSize: 17 },
    footnote: 'At the same age, comorbidity multiplies the expected rate by exp(β₂). At the same comorbidity status, a 10-year age difference multiplies it by exp(β₁), comparing older with younger patients.',
    footnoteHeight: 1.0, footnoteFontSize: 19,
  });

  const labels = { '(Intercept)': 'Intercept', age_decades: 'Age (per decade)', comorbidityYes: 'With comorbidity' };
  const poisson = data.comorbidity_ratio;
  const ageCoefficient = data.fixed.find(r => r.term === 'age_decades').estimate;
  const ageRatio = Math.exp(ageCoefficient);
  const [without, withComorbidity] = data.predicted;
  addConceptPanelsSlide(pptx, {
    title: 'Model results and predicted annual admissions',
    panels: [
      { title: 'COEFFICIENTS ON THE LOG SCALE', weight: 1.16, blocks: [
        table([{ label: 'Term', weight: 2.8 }, numeric('Estimate', 1.2), numeric('SE', .88), numeric('p-value', 1.1)],
          data.fixed.map(r => [labels[r.term], format(r.estimate, 3), format(r.se, 3),
            r.p < .001 ? '< .001' : format(r.p, 3)]), 2.12),
        equation('exp(' + format(ageCoefficient, 3) + ') ≈ ' + format(ageRatio)),
        text('At the same comorbidity status, patients 10 years older have an estimated ' +
          Math.round(100 * (ageRatio - 1)) + '% higher admission rate.', 19),
      ] },
      { title: 'EXPECTED COUNTS AT AGE 65', blocks: [
        table([{ label: 'Comorbidity', weight: 1.5 }, numeric('Mean'), numeric('95% CI', 1.65)],
          data.predicted.map(r => [r.comorbidity, format(r.estimate), interval(r)]), 1.64),
        equation('exp(' + format(data.fixed.find(r => r.term === 'comorbidityYes').estimate, 3) + ') ≈ ' + format(poisson.ratio)),
        text('Dividing the predicted counts gives ' + format(withComorbidity.estimate) + ' / ' + format(without.estimate) + ' ≈ ' + format(poisson.ratio) + '.', 19),
        text('At the same age, the estimated admission rate is ' + Math.round(100 * (poisson.ratio - 1)) +
          '% higher with comorbidity (rate ratio 95% CI ' + interval(poisson) + ').', 18),
      ] },
    ],
  });

  figure('Checking the fitted mean across age groups', 'admissions_mean_check',
    'The model uses age in decades. Each triangle averages individual fitted counts within an age band. The model captures the rise with age, with larger gaps in the older groups without comorbidity.');

  figure('Overdispersion in admission counts', 'admissions_overdispersion',
    'At the same age and comorbidity status, overdispersion means counts vary more than the Poisson model predicts. Ignoring this extra variation can make the confidence interval for the comorbidity rate ratio too narrow.');

  const patient = data.example[1];
  addConceptPanelsSlide(pptx, {
    title: 'Checking for overdispersion in the admissions data',
    panels: [
      { title: 'PEARSON RESIDUAL FOR ONE PATIENT', blocks: [
        text('Subtract the fitted count from the observed count. Divide by the Poisson standard deviation, the square root of the fitted count.'),
        text('Patient 2 had ' + patient.admissions + ' admissions. The model predicted ' + format(data.patient2_mean) + '.'),
        equation('(' + patient.admissions + ' − ' + format(data.patient2_mean) + ') / √' + format(data.patient2_mean) + ' ≈ ' + format(data.patient2_residual, 1)),
      ] },
      { title: 'DISPERSION IN THE FITTED MODEL', blocks: [
        text('Divide the sum of squared Pearson residuals by the residual degrees of freedom.'),
        text('Here, 1,000 patients and three coefficients give 997 residual degrees of freedom.', 19),
        equation(format(data.pearson_sum) + ' / ' + data.residual_df + ' ≈ ' + format(data.dispersion, 3)),
        text('The scatter in these data is close to what the Poisson model predicts.', 19),
        text('With overdispersion, quasi-Poisson gives the same rate ratio with a wider confidence interval.', 19),
      ] },
    ],
  });

}
module.exports = { addHeartFailureSlides };
