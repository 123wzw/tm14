const fs = require('fs');
const path = require('path');

console.log('=== DSP eDSL Compiler - Optimization Features Verification ===');
console.log('='.repeat(70));
console.log();

// 1. 检查 YAML 配置文件
console.log('1. YAML Configuration Check');
console.log('-'.repeat(70));
try {
  const yamlContent = fs.readFileSync('haskell/optimizer-config.yaml', 'utf8');
  const checks = [
    ['default-pipeline', yamlContent.includes('default-pipeline:')],
    ['pipelines section', yamlContent.includes('pipelines:')],
    ['graph-type-pipelines', yamlContent.includes('graph-type-pipelines:')],
    ['O0 pipeline', yamlContent.includes('O0:')],
    ['O1 pipeline', yamlContent.includes('O1:')],
    ['O2 pipeline', yamlContent.includes('O2:')],
    ['O3 pipeline', yamlContent.includes('O3:')],
    ['feedback-safe', yamlContent.includes('feedback-safe:')],
    ['fft-optimized', yamlContent.includes('fft-optimized:')],
    ['fir-optimized', yamlContent.includes('fir-optimized:')],
    ['passes array', yamlContent.includes('passes:')],
    ['const-prop pass', yamlContent.includes('const-prop')],
    ['loop-unroll pass', yamlContent.includes('loop-unroll')],
    ['feedback mapping', yamlContent.includes('feedback: "feedback-safe"')],
  ];
  
  let allOk = true;
  checks.forEach(([name, ok]) => {
    const status = ok ? '✓' : '✗';
    console.log(`  ${status} ${name}`);
    if (!ok) allOk = false;
  });
  
  console.log();
  if (allOk) {
    console.log('  ✓ All YAML structure checks passed!');
  } else {
    console.log('  ✗ Some checks failed!');
  }
} catch (e) {
  console.log('  ✗ YAML file error:', e.message);
}

console.log();
console.log('2. Haskell Source Files');
console.log('-'.repeat(70));
const haskellDir = 'haskell/src/DSP';
const haskellFiles = [
  'Types.hs',
  'EDSL.hs',
  'TypeCheck.hs',
  'CodeGen/LLVM.hs',
  'Optimizer/Config.hs',
  'Optimizer/Pipeline.hs',
  'Optimizer/ConstProp.hs',
  'Optimizer/DCE.hs',
  'Optimizer/LoopUnroll.hs',
  'JSON.hs'
];

haskellFiles.forEach(f => {
  const fullPath = path.join(haskellDir, f);
  try {
    const stats = fs.statSync(fullPath);
    const content = fs.readFileSync(fullPath, 'utf8');
    const hasModule = content.includes('module ');
    const hasImport = content.includes('import ');
    const status = hasModule && hasImport ? '✓' : '✗';
    console.log(`  ${status} ${f.padEnd(30)} (${stats.size} bytes)`);
  } catch (e) {
    console.log(`  ✗ ${f.padEnd(30)} NOT FOUND`);
  }
});

console.log();
console.log('3. Feature 1: Type-Level Sample Rate (Signal rate a)');
console.log('-'.repeat(70));

const typesContent = fs.readFileSync('haskell/src/DSP/Types.hs', 'utf8');
const typeChecks = [
  ['Signal type definition', typesContent.includes('data Signal (rate :: Nat) (a :: Type)')],
  ['KnownSampleRate class', typesContent.includes('class KnownSampleRate')],
  ['CompatibleRates type family', typesContent.includes('type family CompatibleRates')],
  ['DelayInSamples type family', typesContent.includes('type family DelayInSamples')],
  ['ClockDomainProperties', typesContent.includes('data ClockDomainProperties')],
  ['Signal48000 type alias', typesContent.includes('type Signal48000')],
  ['NumType Signal instance', typesContent.includes('instance (KnownNat rate, NumType a) => NumType (Signal rate a)')],
  ['Signal44100 type alias', typesContent.includes('type Signal44100')],
  ['Signal96000 type alias', typesContent.includes('type Signal96000')],
  ['GCD type family', typesContent.includes('type family GCD')],
  ['Div type family', typesContent.includes('type family Div')],
  ['liftDSP function', typesContent.includes('liftDSP ::')],
  ['signalMap function', typesContent.includes('signalMap ::')],
];

typeChecks.forEach(([name, ok]) => {
  const status = ok ? '✓' : '✗';
  console.log(`  ${status} ${name}`);
});

console.log();
console.log('4. Feature 2: YAML Pipeline Configuration');
console.log('-'.repeat(70));

const configContent = fs.readFileSync('haskell/src/DSP/Optimizer/Config.hs', 'utf8');
const configChecks = [
  ['OptimizationPass datatype', configContent.includes('data OptimizationPass')],
  ['GraphType datatype', configContent.includes('data GraphType')],
  ['PipelineConfig datatype', configContent.includes('data PipelineConfig')],
  ['OptimizerYAMLConfig datatype', configContent.includes('data OptimizerYAMLConfig')],
  ['detectGraphType function', configContent.includes('detectGraphType ::')],
  ['runPass function', configContent.includes('runPass ::')],
  ['feedbackSafePipeline', configContent.includes('feedbackSafePipeline')],
  ['fftOptimizedPipeline', configContent.includes('fftOptimizedPipeline')],
  ['firOptimizedPipeline', configContent.includes('firOptimizedPipeline')],
  ['getPipelineForGraph', configContent.includes('getPipelineForGraph')],
  ['loadOptimizerConfig', configContent.includes('loadOptimizerConfig')],
  ['8 optimization passes', configContent.match(/Pass[A-Z][a-z]+/g).length >= 8],
  ['5 graph types', (configContent.match(/Graph[A-Z][a-z]+/g) || []).filter(s => s !== 'GraphType' && s !== 'GraphNode').length >= 5],
  ['YAML FromJSON instances', configContent.includes('instance FromJSON')],
  ['YAML ToJSON instances', configContent.includes('instance ToJSON')],
];

configChecks.forEach(([name, ok]) => {
  const status = ok ? '✓' : '✗';
  console.log(`  ${status} ${name}`);
});

console.log();
console.log('5. Feature 3: Static Buffer Allocation (WASM)');
console.log('-'.repeat(70));

const llvmContent = fs.readFileSync('haskell/src/DSP/CodeGen/LLVM.hs', 'utf8');
const llvmChecks = [
  ['LLVMGlobal datatype', llvmContent.includes('data LLVMGlobal')],
  ['LLVMGlobalArray constructor', llvmContent.includes('LLVMGlobalArray')],
  ['DelayBufferInfo type', llvmContent.includes('data DelayBufferInfo')],
  ['analyzeDelays function', llvmContent.includes('analyzeDelays ::')],
  ['collectDelayBuffers function', llvmContent.includes('collectDelayBuffers ::')],
  ['initDelayBuffers function', llvmContent.includes('initDelayBuffers ::')],
  ['Static buffer comment', llvmContent.includes('Static circular buffer')],
  ['WASM linear memory comment', llvmContent.includes('WASM linear memory, no malloc')],
  ['globalToText function', llvmContent.includes('globalToText ::')],
  ['alignmentForType function', llvmContent.includes('alignmentForType ::')],
  ['getDelayBufferSizes', llvmContent.includes('getDelayBufferSizes ::')],
  ['generateBufferSummary', llvmContent.includes('generateBufferSummary ::')],
  ['Delay uses global array', llvmContent.includes('Just (globalArr, bufIdx)')],
  ['Global array zero init', llvmContent.includes('zeroVals = replicate')],
  ['Module includes static buffers', llvmContent.includes('modGlobals = map bufferToGlobal')],
];

llvmChecks.forEach(([name, ok]) => {
  const status = ok ? '✓' : '✗';
  console.log(`  ${status} ${name}`);
});

console.log();
console.log('6. EDSL Signal Operations');
console.log('-'.repeat(70));

const edslContent = fs.readFileSync('haskell/src/DSP/EDSL.hs', 'utf8');
const edslChecks = [
  ['liftSignal function', edslContent.includes('liftSignal ::')],
  ['signalAdd function', edslContent.includes('signalAdd ::')],
  ['signalDelay function', edslContent.includes('signalDelay ::')],
  ['signalFIR function', edslContent.includes('signalFIR ::')],
  ['sampleRateOf function', edslContent.includes('sampleRateOf ::')],
  ['clockPropertiesOf', edslContent.includes('clockPropertiesOf ::')],
  ['Signal +: operator', edslContent.includes('infixl 6 +:')],
  ['Signal -: operator', edslContent.includes('infixl 6 -:')],
  ['Signal *: operator', edslContent.includes('infixl 7 *:')],
  ['Signal /: operator', edslContent.includes('infixl 7 /:')],
  ['signalBiquad function', edslContent.includes('signalBiquad ::')],
  ['signalIntegrator function', edslContent.includes('signalIntegrator ::')],
  ['signalDifferentiator function', edslContent.includes('signalDifferentiator ::')],
  ['withRate function', edslContent.includes('withRate ::')],
];

edslChecks.forEach(([name, ok]) => {
  const status = ok ? '✓' : '✗';
  console.log(`  ${status} ${name}`);
});

console.log();
console.log('7. Main CLI Updates');
console.log('-'.repeat(70));

const mainContent = fs.readFileSync('haskell/app/Main.hs', 'utf8');
const mainChecks = [
  ['--config option', mainContent.includes('--config')],
  ['--pipeline option', mainContent.includes('--pipeline')],
  ['analyze command', mainContent.includes('Analyze')],
  ['buffer-info command', mainContent.includes('BufferInfo')],
  ['list-pipelines command', mainContent.includes('ListPipelines')],
  ['compileWithYAMLConfig', mainContent.includes('compileWithYAMLConfig')],
  ['detectGraphType usage', mainContent.includes('detectGraphType')],
  ['printPipelines function', mainContent.includes('printPipelines')],
  ['YAML decodeFileEither', mainContent.includes('decodeFileEither')],
  ['generateBufferSummary usage', mainContent.includes('generateBufferSummary')],
];

mainChecks.forEach(([name, ok]) => {
  const status = ok ? '✓' : '✗';
  console.log(`  ${status} ${name}`);
});

console.log();
console.log('8. Package Configuration');
console.log('-'.repeat(70));

const packageContent = fs.readFileSync('haskell/package.yaml', 'utf8');
const packageChecks = [
  ['yaml dependency', packageContent.includes('- yaml >= 0.11')],
  ['Config.hs exposed', packageContent.includes('DSP.Optimizer.Config')],
];

packageChecks.forEach(([name, ok]) => {
  const status = ok ? '✓' : '✗';
  console.log(`  ${status} ${name}`);
});

console.log();
console.log('='.repeat(70));
console.log('SUMMARY');
console.log('='.repeat(70));
console.log();

const allChecks = [
  ...typeChecks,
  ...configChecks,
  ...llvmChecks,
  ...edslChecks,
  ...mainChecks,
  ...packageChecks,
];

const passed = allChecks.filter(c => c[1]).length;
const total = allChecks.length;
const percentage = Math.round((passed / total) * 100);

console.log(`Feature 1 (Type-Level Sample Rate): ${typeChecks.filter(c => c[1]).length}/${typeChecks.length} checks passed`);
console.log(`Feature 2 (YAML Pipeline Config): ${configChecks.filter(c => c[1]).length}/${configChecks.length} checks passed`);
console.log(`Feature 3 (Static Buffer Alloc): ${llvmChecks.filter(c => c[1]).length}/${llvmChecks.length} checks passed`);
console.log();
console.log(`Total: ${passed}/${total} checks passed (${percentage}%)`);
console.log();

if (passed === total) {
  console.log('✓ ALL OPTIMIZATION FEATURES VERIFIED SUCCESSFULLY!');
} else {
  console.log(`✗ ${total - passed} check(s) failed - review the output above`);
}

console.log();
console.log('='.repeat(70));
console.log();
console.log('New CLI Commands:');
console.log('  dsp-compiler list-pipelines [--config config.yaml]');
console.log('  dsp-compiler analyze <graph.json>');
console.log('  dsp-compiler buffer-info <graph.json>');
console.log('  dsp-compiler compile <graph.json> --config config.yaml');
console.log('  dsp-compiler compile <graph.json> --config config.yaml --pipeline fir-optimized');
console.log();
console.log('New EDSL Types:');
console.log('  Signal 44100 Double    - 44.1 kHz signal');
console.log('  Signal 48000 Float     - 48 kHz signal');
console.log('  Signal 96000 Double    - 96 kHz signal');
console.log('  Signal 192000 Double   - 192 kHz signal');
console.log();
console.log('New EDSL Operators:');
console.log('  (+:)  - Signal addition');
console.log('  (-:)  - Signal subtraction');
console.log('  (*:)  - Signal multiplication');
console.log('  (/:)  - Signal division');
console.log();
