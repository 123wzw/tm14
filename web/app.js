const app = Elm.Main.init({
    node: document.getElementById('app')
});

let llvmModule = null;
let executionEngine = null;

async function initLLVM() {
    try {
        if (typeof createLLVM === 'function') {
            llvmModule = await createLLVM();
            app.ports.llvmStatus.send({ status: 'ready', message: 'LLVM WASM 已初始化' });
        } else {
            app.ports.llvmStatus.send({ 
                status: 'warning', 
                message: 'LLVM WASM 模块未加载，使用模拟模式' 
            });
        }
    } catch (e) {
        app.ports.llvmStatus.send({ 
            status: 'error', 
            message: 'LLVM 初始化失败: ' + e.message 
        });
    }
}

app.ports.compileAndRun.subscribe(async function(data) {
    try {
        const response = await fetch('/compile', {
            method: 'POST',
            headers: { 'Content-Type': 'application/json' },
            body: JSON.stringify(data)
        });

        const result = await response.json();
        
        if (result.success) {
            app.ports.compilationResult.send({
                success: true,
                llvmIR: result.llvmIR,
                message: '编译成功'
            });

            if (llvmModule && result.llvmIR) {
                try {
                    const jitResult = await jitExecute(result.llvmIR);
                    app.ports.executionResult.send({
                        success: true,
                        output: jitResult.output,
                        timing: jitResult.timing
                    });
                } catch (e) {
                    app.ports.executionResult.send({
                        success: false,
                        error: 'JIT 执行失败: ' + e.message
                    });
                }
            } else {
                app.ports.executionResult.send({
                    success: true,
                    output: '模拟执行完成（LLVM WASM 未加载）',
                    timing: 0
                });
            }
        } else {
            app.ports.compilationResult.send({
                success: false,
                error: result.error
            });
        }
    } catch (e) {
        app.ports.compilationResult.send({
            success: false,
            error: '网络请求失败: ' + e.message
        });
    }
});

async function jitExecute(llvmIR) {
    return new Promise((resolve, reject) => {
        const startTime = performance.now();
        
        try {
            const module = llvmModule.parseIR(llvmIR);
            module.verify();
            
            if (!executionEngine) {
                executionEngine = llvmModule.createExecutionEngine();
            }
            
            executionEngine.addModule(module);
            
            const dspFunc = executionEngine.getFunction('dsp_process');
            if (dspFunc) {
                const input = new Float64Array(256);
                for (let i = 0; i < 256; i++) {
                    input[i] = Math.sin(2 * Math.PI * i / 32) + 0.5 * Math.sin(2 * Math.PI * i / 8);
                }
                
                const output = new Float64Array(256);
                dspFunc(input, output, 256);
                
                const endTime = performance.now();
                resolve({
                    output: Array.from(output).map(v => v.toFixed(6)).join('\n'),
                    timing: endTime - startTime
                });
            } else {
                reject(new Error('未找到 dsp_process 函数'));
            }
        } catch (e) {
            reject(e);
        }
    });
}

app.ports.exportGraph.subscribe(function(graph) {
    const dataStr = JSON.stringify(graph, null, 2);
    const blob = new Blob([dataStr], { type: 'application/json' });
    const url = URL.createObjectURL(blob);
    const a = document.createElement('a');
    a.href = url;
    a.download = 'dsp-graph.json';
    a.click();
    URL.revokeObjectURL(url);
});

app.ports.importGraph.subscribe(function() {
    const input = document.createElement('input');
    input.type = 'file';
    input.accept = '.json';
    input.onchange = function(e) {
        const file = e.target.files[0];
        const reader = new FileReader();
        reader.onload = function(event) {
            try {
                const graph = JSON.parse(event.target.result);
                app.ports.graphImported.send(graph);
            } catch (err) {
                app.ports.compilationResult.send({
                    success: false,
                    error: 'JSON 解析失败: ' + err.message
                });
            }
        };
        reader.readAsText(file);
    };
    input.click();
});

initLLVM();
