const { addConceptPanelsSlide } = require('../../slides-common/js/concept_panels');
const { addTeachingTableSlide } = require('../../slides-common/js/teaching_table');
const data = require('./assets/british_doctors_results.json');

function addBritishDoctorsSlides(pptx) {
  const numeric = (label, weight = 1) => ({ label, weight, align: 'center' });
  const heading = { label: 'Smoking status', weight: 1.4 };
  const text = value => ({ text: value, fontSize: 20 });
  const equation = value => ({ text: value, fontSize: 24, bold: true });
  const smokers = data.groups.find(group => group.smoking === 'Smokers');
  const nonSmokers = data.groups.find(group => group.smoking === 'Non-smokers');
  const groups = [smokers, nonSmokers];
  const rate = group => group.rate_per_1000.toFixed(2);
  const personYears = group => group.person_years.toLocaleString('en-GB');

  addConceptPanelsSlide(pptx, {
    title: 'Coronary deaths in British doctors',
    panels: [
      { title: 'THE BRITISH DOCTORS STUDY', blocks: [
        text('The study followed male British doctors and recorded deaths from coronary artery disease.'),
        { text: 'Among doctors aged 55–64, how did the coronary death rate differ between smokers and non-smokers?', fontSize: 21, bold: true },
        { text: 'Doll and Hill (1966), boot::breslow.', fontSize: 15, muted: true },
      ] },
      { title: 'OBSERVED DEATHS AT AGES 55–64', blocks: [
        { h: 2.0, table: { columns: [heading, numeric('Coronary deaths', 1.2)],
          rows: groups.map(group => [group.smoking, group.deaths]),
          firstColumnBold: false, headerHeight: .52, fontSize: 21 } },
      ] },
    ],
  });

  addTeachingTableSlide(pptx, {
    title: 'Observed coronary death rates',
    intro: 'Person-years add up the time each doctor contributed while aged 55–64.',
    columns: [heading, numeric('Coronary deaths'), numeric('Person-years'),
      numeric('Deaths per 1,000 person-years', 1.9)],
    rows: groups.map(group => [group.smoking, group.deaths, personYears(group), rate(group)]),
    tableOptions: { firstColumnBold: false, headerHeight: .65, headerFontSize: 17 },
    footnote: `Smokers contributed about five times as much follow-up as non-smokers.\nSmokers’ rate = (${smokers.deaths} / ${personYears(smokers)}) × 1,000 ≈ ${rate(smokers)} deaths per 1,000 person-years.`,
    footnoteHeight: .88, footnoteFontSize: 19,
  });

  addTeachingTableSlide(pptx, {
    title: 'Exposure time and expected counts',
    intro: 'Expected deaths = person-years of follow-up × death rate per person-year',
    columns: [numeric('Person-years of follow-up', 1.4),
      numeric('Death rate per person-year', 1.5), numeric('Expected deaths', 1.6)],
    rows: [
      ['1,000', '0.0049', '1,000 × 0.0049 = 4.9'],
      ['2,000', '0.0049', '2,000 × 0.0049 = 9.8'],
    ],
    tableOptions: { firstColumnBold: false, headerHeight: .65, headerFontSize: 17 },
    footnote: 'Using the observed non-smoker rate of 4.9 deaths per 1,000 person-years, doubling follow-up doubles the expected number of deaths.',
    footnoteHeight: .86, footnoteFontSize: 19,
  });

  addConceptPanelsSlide(pptx, {
    title: 'Poisson regression with an offset',
    panels: [
      { title: 'THE DEATH COUNT IN GROUP i', blocks: [
        equation('Yᵢ ∼ Poisson(μᵢ)'),
        text('μᵢ is the expected number of coronary deaths over Tᵢ person-years of follow-up.'),
        equation('μᵢ = Tᵢ × exp(β₀ + β₁Sᵢ)'),
        text('Sᵢ is 1 for smokers and 0 for non-smokers. The exponential gives the death rate per person-year.'),
      ] },
      { title: 'THE OFFSET ON THE LOG SCALE', blocks: [
        equation('log(μᵢ) = log(Tᵢ) + β₀ + β₁Sᵢ'),
        text('The offset is log(Tᵢ). Its coefficient is fixed at 1 because doubling follow-up at the same rate doubles the expected count.'),
        text('The model estimates β₁, the log rate ratio comparing smokers with non-smokers.'),
      ] },
    ],
  });

  addConceptPanelsSlide(pptx, {
    title: 'Smoking and the coronary death rate',
    panels: [
      { title: 'COMPARING THE OBSERVED RATES', blocks: [
        text('Coronary deaths per 1,000 person-years'),
        { h: 1.7, table: { columns: [heading, numeric('Rate')],
          rows: groups.map(group => [group.smoking, rate(group)]),
          firstColumnBold: false, headerHeight: .46, fontSize: 20 } },
        equation(`${rate(smokers)} / ${rate(nonSmokers)} ≈ ${data.ratio.toFixed(2)}`),
      ] },
      { title: 'RATE RATIO FROM THE OFFSET MODEL', blocks: [
        equation(`exp(${Math.log(data.ratio).toFixed(3)}) ≈ ${data.ratio.toFixed(2)}`),
        text(`95% CI: ${data.lower.toFixed(2)} to ${data.upper.toFixed(2)}`),
        text(`Among doctors aged 55–64, smokers had an estimated ${Math.round(100 * (data.ratio - 1))}% higher coronary death rate than non-smokers.`),
      ] },
    ],
  });
}

module.exports = { addBritishDoctorsSlides };
