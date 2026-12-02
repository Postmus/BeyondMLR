const path = require('node:path');
const { addFigureSlide } = require('../../slides-common/js/pptx_layout_primitives');
const { addConceptPanelsSlide } = require('../../slides-common/js/concept_panels');
const { addTeachingTableSlide } = require('../../slides-common/js/teaching_table');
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
  addConceptPanelsSlide(pptx, {
    title: 'Heart failure admissions during one year',
    panels: [
      { title: 'STUDY DESIGN', blocks: [
        text('In this simulated cohort, 1,000 patients were each followed for one year. Each hospital admission for heart failure counted as one event.'),
        text('A patient can have 0, 1, 2 or more admissions. The six patients shown had eight admissions in total, an average of 1.33 each.'),
        { text: 'At the same age, how does the expected number of admissions differ between patients with and without comorbidity?', bold: true, fontSize: 19 },
      ] },
      { title: 'THE FIRST SIX PATIENTS', blocks: [
        table([numeric('Patient'), numeric('Age (years)', 1.3), numeric('Comorbidity', 1.5), numeric('Admissions', 1.4)],
          data.example.map(r => [r.id, r.age, r.comorbidity, r.admissions]), 3.6),
      ] },
    ],
  });

  figure('Exploratory data analysis of annual admissions', 'admission_counts',
    'The dashed lines mark the observed group means. Each group includes patients of different ages. The regression model will compare patients at the same age.');

  addConceptPanelsSlide(pptx, {
    title: 'The Poisson distribution and its rate parameter',
    panels: [
      { title: 'A MODEL FOR EVENT COUNTS', blocks: [
        text('Let Y count the number of heart failure admissions for one patient during one year.'),
        equation('Y ∼ Poisson(λ)'),
        text('The probability of exactly k admissions, for k = 0, 1, 2, …, is'),
        equation('P(Y = k) = exp(−λ) λᵏ / k!'),
      ] },
      { title: 'THE MEANING OF λ', blocks: [
        text('λ is the expected count over the observation period. With one year per patient, λ = 3 corresponds to a rate of three admissions per patient-year.'),
        equation('E(Y) = Var(Y) = λ'),
        text('Even with an expected count of three, a patient can have zero admissions. The model gives this a probability of exp(−3), about 5%.'),
      ] },
    ],
  });

  figure('Poisson probabilities at two expected counts', 'poisson_means',
    'As λ increases from 1 to 3, the probability of zero admissions falls from about 37% to 5%. The distribution shifts toward higher counts and its variance increases from 1 to 3.');

  addConceptPanelsSlide(pptx, {
    title: 'Poisson model for annual admissions',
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
