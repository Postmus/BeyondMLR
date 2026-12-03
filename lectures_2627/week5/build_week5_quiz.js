const path = require('node:path');
const pptxgen = require('pptxgenjs');
const { FONT_FAMILIES } = require('../../slides-common/js/blr_theme');
const { defineTemplateMasters, addSectionSlide } = require('../../slides-common/js/pptx_layout_primitives');
const { writePresentation } = require('../../slides-common/js/write_presentation');
const { warnIfSlideHasOverlaps, warnIfSlideElementsOutOfBounds } = require('../week1/pptxgenjs_helpers/layout');
const { addRecapQuizSlides } = require('./recap_quiz');

const pptx = new pptxgen();
pptx.layout = 'LAYOUT_WIDE';
pptx.author = 'Dr Douwe Postmus';
pptx.title = 'Beyond MLR | Course recap quiz';
pptx.subject = 'Course recap quiz for Weeks 1–4';
pptx.lang = 'en-GB';
pptx.theme = { headFontFace: FONT_FAMILIES.sans, bodyFontFace: FONT_FAMILIES.sans, lang: 'en-GB' };
defineTemplateMasters(pptx);

addSectionSlide(pptx, { sectionLabel: 'WEEKS 1–4', sectionTitle: 'Course recap quiz' });
addRecapQuizSlides(pptx);

pptx._slides.forEach(slide => {
  slide.addNotes('');
  warnIfSlideHasOverlaps(slide, pptx, { ignoreLines: true });
  warnIfSlideElementsOutOfBounds(slide, pptx);
});

writePresentation(pptx, path.join(__dirname, 'Beyond_MLR_Week_5_Quiz.pptx'))
  .then(() => console.log(`Built the Week 5 quiz with ${pptx._slides.length} slides.`))
  .catch(error => { console.error(error); process.exitCode = 1; });
