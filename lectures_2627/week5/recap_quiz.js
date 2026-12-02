const { addConceptPanelsSlide } = require('../../slides-common/js/concept_panels');

// Keep the shuffled presentation order stable across builds.
const questions = [
  {
    title: 'Study time and tutoring',
    scenario: 'A researcher suspects that the association between study time and exam score differs between schools with and without tutoring.',
    prompt: 'Which model term directly tests that idea?',
    choices: ['A school random intercept.', 'A main effect for tutoring.',
      'An interaction between study time and tutoring.'],
  },
  {
    title: 'Grading essays',
    scenario: 'Every essay is graded by the same four examiners. Some essays are stronger than others, and some examiners grade more generously.',
    prompt: 'How are essays and examiners related in this design?',
    choices: ['Essays are nested within examiners.', 'Examiners are nested within essays.',
      'Essays and examiners are crossed.'],
  },
  {
    title: 'Variation in exam scores',
    scenario: 'A random-intercept model for exam scores estimates a between-school variance of 16 and a within-school variance of 64.',
    prompt: 'What proportion of the total variance is between schools?',
    choices: ['20%', '25%', '80%'],
  },
  {
    title: 'Comparing blood pressure trends',
    scenario: 'Two models describe average change in blood pressure over time. One uses a straight line and the other adds a quadratic term. Both use the same observations and random effects.',
    prompt: 'How should the models be fitted for a likelihood-ratio test of the quadratic term?',
    choices: ['Fit both by maximum likelihood (ML).',
      'Fit both by restricted maximum likelihood (REML).',
      'Fit the linear model by ML and the quadratic model by REML.'],
  },
  {
    title: 'Employees in different departments',
    scenario: 'Employees work in departments, and each department belongs to one company. A model includes random intercepts for company and for department within company.',
    prompt: 'Which intercepts do two employees in different departments of the same company share?',
    choices: ['Both intercepts.', 'The company intercept only.', 'Neither intercept.'],
  },
  {
    title: 'Fatigue at three visits',
    scenario: 'Fatigue is measured before treatment, one month later and two months later. The researcher wants the mean to be free to rise in the first month and fall in the second.',
    prompt: 'Which choice allows that pattern?',
    choices: ['A single linear term for time.', 'A single linear term for time, centered at month one.',
      'Time as a three-level factor.'],
  },
  {
    title: 'Recruiting pupils in a teaching trial',
    scenario: 'Twenty schools are randomized to two teaching methods. Every pupil in a school receives its assigned method.',
    prompt: 'If the researchers recruit twice as many pupils in the same schools, what increases?',
    choices: ['The precision with which each school’s mean can be estimated.',
      'The number of independently randomized units.', 'Both of these.'],
  },
  {
    title: 'Treatment allocation within clinics',
    scenario: 'Eight clinics each randomize half their patients to treatment A and half to treatment B. Average recovery time differs substantially between clinics, and the treatment effect is the same in every clinic.',
    prompt: 'What would you expect when clinic is added as a fixed effect?',
    choices: ['The estimated treatment difference gets smaller.',
      'The estimated difference stays the same and its standard error typically gets smaller.',
      'The estimated difference stays the same and its standard error typically gets larger.'],
  },
  {
    title: 'A childhood growth curve',
    scenario: 'Children’s heights are measured repeatedly. A growth model includes age and age squared, with age coded as weeks since the child’s tenth birthday.',
    prompt: 'What does the coefficient of the linear age term describe?',
    choices: ['Mean height on the tenth birthday.', 'The slope of the mean growth curve on the tenth birthday.',
      'Average weekly growth across the entire follow-up.'],
  },
  {
    title: 'Comparing tools across workshops',
    scenario: 'Each of 12 workshops tests both an old tool and a new tool. We want to know how much the new tool’s advantage varies across workshops.',
    prompt: 'Which quantity answers that question?',
    choices: ['The standard error of the average tool effect.',
      'The standard deviation of the workshop random intercepts.',
      'The standard deviation of the random tool slopes.'],
  },
];

function addRecapQuizSlides(pptx) {
  const labels = ['A', 'B', 'C'];
  questions.forEach(({ title, scenario, prompt, choices }, index) => {
    addConceptPanelsSlide(pptx, {
      title: `Question ${index + 1} · ${title}`,
      panels: [{ blocks: [
        { text: scenario, fontSize: 22, gap: .22 },
        { text: prompt, fontSize: 23, bold: true, gap: .32 },
        ...choices.map((choice, i) => ({ text: `${labels[i]}.  ${choice}`, fontSize: 22, gap: .18 })),
      ] }],
    });
  });
}

module.exports = { addRecapQuizSlides };
