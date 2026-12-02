const path = require('node:path');
const { addFigureSlide } = require('../../slides-common/js/pptx_layout_primitives');
const { addConceptPanelsSlide } = require('../../slides-common/js/concept_panels');
const { addStudyOverviewSlide } = require('../../slides-common/js/course_builders');
const { addTeachingTableSlide } = require('../../slides-common/js/teaching_table');
const data = require('./assets/british_doctors_results.json');

function addBritishDoctorsSlides(pptx) {
  const numeric = (label, weight = 1) => ({ label, weight, align: 'center' });
  const text = value => ({ text: value, fontSize: 20 });
  const equation = value => ({ text: value, fontSize: 24, bold: true });
  const asset = name => path.join(__dirname, 'assets', name + '.png');
  const interval = result => `${result.lower.toFixed(2)} to ${result.upper.toFixed(2)}`;
  const nonSmokers = data.groups.filter(group => group.smoking === 'Non-smokers');
  const smokers = data.groups.filter(group => group.smoking === 'Smokers');
  const personYears = group => group.person_years.toLocaleString('en-GB');

  addStudyOverviewSlide(pptx, {
    title: 'The British Doctors Study',
    studyTitle: 'STUDY DESIGN AND DATA',
    bullets: [
      'The study followed male British doctors and recorded deaths from coronary artery disease.',
      'The data give death counts and person-years of follow-up by smoking status across five age bands.',
      'Doll and Hill (1966), boot::breslow.',
    ],
    question: [
      'Within an age band, how do coronary death rates compare between smokers and non-smokers?',
      'Does the smoker-to-non-smoker rate ratio vary with age?',
    ],
    questionHeight: 2.5,
    assetPath: asset('british_doctors_study'),
  });

  addTeachingTableSlide(pptx, {
    title: 'Coronary deaths and person-years of follow-up',
    intro: 'Person-years add up the time doctors contributed to each age band and smoking group.',
    columns: [{ label: 'Age band (years)', weight: 1.15 }, numeric('Deaths'), numeric('Person-years', 1.25),
      numeric('Deaths'), numeric('Person-years', 1.25)],
    rows: nonSmokers.map((group, i) => [
      group.age_band, group.deaths, personYears(group), smokers[i].deaths, personYears(smokers[i]),
    ]),
    tableOptions: {
      headerHeight: .48,
      groupHeaderHeight: .47,
      columnGroups: [{ count: 1 }, { label: 'Non-smokers', count: 2 }, { label: 'Smokers', count: 2 }],
    },
    footnote: 'Follow-up differs across groups. We put the counts on a common scale by dividing deaths by person-years and multiplying by 1,000.',
    footnoteHeight: .73, footnoteFontSize: 18,
  });

  addFigureSlide(pptx, {
    title: 'Observed coronary death rates by age and smoking',
    assetPath: asset('british_doctors_rates_by_age'),
    caption: 'Each point gives the rate for one age band and smoking group. On this log scale, a constant rate ratio would give a constant vertical gap. Does the gap look similar across ages?',
    captionHeight: .95, captionFontSize: 17, captionMinFontSize: 17,
  });

  addTeachingTableSlide(pptx, {
    title: 'Exposure time and expected counts',
    intro: 'Expected deaths = person-years of follow-up × death rate per person-year',
    columns: [numeric('Person-years of follow-up', 1.4),
      numeric('Death rate per person-year', 1.5), numeric('Expected deaths', 1.6)],
    rows: [
      ['1,000', '0.005', '1,000 × 0.005 = 5'],
      ['2,000', '0.005', '2,000 × 0.005 = 10'],
    ],
    tableOptions: { firstColumnBold: false, headerHeight: .65, headerFontSize: 17 },
    footnote: 'In this example, both groups have a rate of 5 deaths per 1,000 person-years. Doubling follow-up doubles the expected count.',
    footnoteHeight: .86, footnoteFontSize: 19,
  });

  addConceptPanelsSlide(pptx, {
    title: 'Poisson regression with an offset',
    panels: [
      { title: 'THE DEATH COUNT IN GROUP i', blocks: [
        equation('Yᵢ ∼ Poisson(μᵢ)'),
        equation('μᵢ = Tᵢ × rᵢ'),
        text('Tᵢ is the group’s person-years of follow-up and rᵢ is its death rate per person-year. Their product μᵢ is the expected death count.'),
      ] },
      { title: 'THE OFFSET ON THE LOG SCALE', blocks: [
        equation('log(μᵢ) = log(Tᵢ) + log(rᵢ)'),
        text('The offset is log(Tᵢ). Its coefficient is fixed at 1, so at the same rate the expected count grows in proportion to follow-up.'),
        text('Age band and smoking status describe log(rᵢ).'),
      ] },
    ],
  });

  const commonRatio = data.common.ratio.toFixed(2);
  const commonModel = 'log(μᵢ) = log(Tᵢ) + β₀ + β₁Sᵢ + β₂Aᵢ₂ + β₃Aᵢ₃ + β₄Aᵢ₄ + β₅Aᵢ₅';
  addConceptPanelsSlide(pptx, {
    title: 'Model with a common smoking rate ratio',
    panels: [{ blocks: [
      equation(commonModel),
      text('For row i, Tᵢ is follow-up in person-years. Sᵢ equals 1 for smokers and 0 for non-smokers.'),
      text('Aᵢ₂, Aᵢ₃, Aᵢ₄ and Aᵢ₅ indicate ages 45–54, 55–64, 65–74 and 75–84. Each is 1 in its named band and 0 otherwise.'),
      text('The reference group is non-smokers aged 35–44. Their log death rate is β₀.'),
      text('The age terms allow a separate baseline rate for each band. Within every band, the model multiplies the non-smoker rate by the same factor, exp(β₁), to obtain the smoker rate.'),
    ] }],
  });

  const commonLabels = {
    '(Intercept)': 'Intercept (β₀)',
    smokingSmokers: 'Smoking (β₁)',
    'age_band45–54': 'Age 45–54 (β₂)',
    'age_band55–64': 'Age 55–64 (β₃)',
    'age_band65–74': 'Age 65–74 (β₄)',
    'age_band75–84': 'Age 75–84 (β₅)',
  };
  const coefficient = value => value.toFixed(3).replace('-', '−');
  const pValue = value => value < 2e-16 ? '< 2e−16' : value.toPrecision(2).replace('e-', 'e−');
  const smokingEstimate = data.common.fixed.find(row => row.term === 'smokingSmokers').estimate;
  addConceptPanelsSlide(pptx, {
    title: 'Results of the common rate ratio model',
    panels: [
      { title: 'COEFFICIENTS ON THE LOG SCALE', blocks: [
        { h: 3.35, table: {
          columns: [{ label: 'Term', weight: 2.45 }, numeric('Estimate', 1.15), numeric('SE', .83),
            numeric('p-value', 1.15)],
          rows: data.common.fixed.map(row => [
            commonLabels[row.term], coefficient(row.estimate), coefficient(row.se), pValue(row.p),
          ]),
          firstColumnBold: false, headerHeight: .48, headerFontSize: 15, fontSize: 16,
          cellPaddingX: .07, cellPaddingY: .03,
        } },
        equation(`exp(${coefficient(smokingEstimate)}) ≈ ${commonRatio}`),
        { text: `95% CI for the rate ratio ${interval(data.common)}`, fontSize: 17 },
      ] },
      { title: 'OBSERVED AND FITTED RATE RATIOS', blocks: [
        { image: asset('british_doctors_common_ratio'), h: 3.65 },
        { text: 'Dots show the observed ratios. The dashed line shows the fitted common ratio. Which observed ratio is furthest away?', fontSize: 17 },
      ] },
    ],
  });

  addConceptPanelsSlide(pptx, {
    title: 'Model with a smoking-by-age interaction',
    panels: [{ blocks: [
      { ...equation(commonModel), gap: .02 },
      equation('+ β₆SᵢAᵢ₂ + β₇SᵢAᵢ₃ + β₈SᵢAᵢ₄ + β₉SᵢAᵢ₅'),
      text('Each interaction multiplies the smoking indicator by an age-band indicator. This lets the smoking rate ratio vary across age bands.'),
      text('At ages 35–44, all age indicators equal zero. The smoking log rate ratio is β₁, so the rate ratio is exp(β₁).'),
      text('At ages 45–54, Aᵢ₂ equals 1 and the other age indicators equal zero. The smoking log rate ratio is β₁ + β₆, so the rate ratio is exp(β₁ + β₆).'),
    ] }],
  });

  addConceptPanelsSlide(pptx, {
    title: 'Likelihood-ratio test for the interaction',
    panels: [
      { title: 'WHAT THE TEST COMPARES', blocks: [
        text('Both models use the same ten counts, the same exposure offsets and a separate baseline rate for each age band.'),
        text('The common-ratio model sets β₆, β₇, β₈ and β₉ to zero. The interaction model estimates these four additional coefficients.'),
      ] },
      { title: 'EVIDENCE THAT THE RATIO VARIES BY AGE', blocks: [
        equation(`χ²(${data.comparison.df}) = ${data.comparison.statistic.toFixed(2)}`),
        equation(`p = ${data.comparison.p.toFixed(3)}`),
        text('The interaction improves the fit. Under the Poisson model, the data support allowing the smoking rate ratio to vary by age band.'),
      ] },
    ],
  });

  addTeachingTableSlide(pptx, {
    title: 'Fitted smoking rate ratios by age band',
    intro: 'Each ratio compares the coronary death rate for smokers with the rate for non-smokers in the same age band.',
    introHeight: .65,
    columns: [{ label: 'Age band (years)', weight: 1.1 }, numeric('Rate ratio'), numeric('95% CI', 1.3)],
    rows: data.age_ratios.map(row => [row.age_band, row.ratio.toFixed(2), interval(row)]),
    tableOptions: { headerHeight: .55, headerFontSize: 17 },
    footnote: 'The estimated ratios decrease across the age bands. In the youngest band, only two deaths among non-smokers contribute to a wide confidence interval.',
    footnoteHeight: .8, footnoteFontSize: 18,
  });
}

module.exports = { addBritishDoctorsSlides };
