use std::collections::HashMap;
use std::io::BufRead;

use comratt_compiler::{
    hybrid::{self, FunRef},
    infer::infer_all,
    source::{Prog, Type},
    types::TypedToplevel,
};
use comratt_vm::{VM, Value};
use comratt_wasmtime_backend::wasmtime_backend::WasmtimeBackend;

fn main() {
    let args: Vec<String> = std::env::args().collect();

    let mut idx = 1;
    let mut dump_ir = false;
    while idx < args.len() {
        match args[idx].as_str() {
            "--run" => idx += 1,
            "--dump-ir" => {
                dump_ir = true;
                idx += 1;
            }
            "-h" | "--help" => {
                eprintln!("usage: comratt [--run] [--dump-ir] <file.cml> [args...]");
                return;
            }
            _ => break,
        }
    }

    let Some(source_path) = args.get(idx) else {
        eprintln!("usage: comratt [--run] [--dump-ir] <file.cml> [args...]");
        std::process::exit(1);
    };

    let source = std::fs::read_to_string(source_path).unwrap_or_else(|e| {
        eprintln!("error: failed to read `{source_path}`: {e}");
        std::process::exit(1);
    });

    let prog = Prog::parse(&source).unwrap_or_else(|e| {
        eprintln!("parse error!\n{e}");
        std::process::exit(1);
    });

    let typed = infer_all(prog);
    let main_param_types: Vec<Type> = typed
        .defs
        .iter()
        .find_map(|def| match def {
            TypedToplevel::TFunDef(name, params, _, _) if name == "main" => {
                Some(params.iter().map(|(_, ty)| ty.clone()).collect())
            }
            _ => None,
        })
        .unwrap_or_default();

    let compiled = hybrid::compile(&typed);

    if dump_ir {
        eprintln!("WASM functions: {:?}", compiled.pure_fn_names);
        eprintln!("Bytecode functions:");
        for (i, f) in compiled.bytecode_fns.iter().enumerate() {
            eprintln!(
                "[{i}] {} (params={}, locals={})",
                f.name, f.param_count, f.local_count
            );
            for (j, op) in f.ops.iter().enumerate() {
                eprintln!("   |{j:3}: {op:?}");
            }
        }
    }

    let output_labels: Vec<String> = compiled.outputs.iter().map(|(n, _)| n.clone()).collect();
    let channel_names: Vec<String> = compiled.channels.iter().map(|(n, _)| n.clone()).collect();
    let fn_map = compiled.fn_map;

    let backend = WasmtimeBackend::new(&compiled.wasm_bytes, &compiled.pure_fn_names)
        .expect("WASM backend init failed");
    let mut vm = VM::new(compiled.bytecode_fns, backend);

    if !output_labels.is_empty() {
        reactive_loop(&mut vm, &fn_map, &output_labels, &channel_names);
    } else {
        pure_run(&mut vm, &fn_map, &main_param_types, &args[2..]);
    }
}

fn reactive_loop(
    vm: &mut VM<WasmtimeBackend>,
    fn_map: &HashMap<String, FunRef>,
    output_labels: &[String],
    channel_names: &[String],
) {
    vm.init_channels(channel_names.len());

    for (i, name) in channel_names.iter().enumerate() {
        eprintln!("  [{i}] {name}");
    }
    eprintln!("Input channel data: <channel_idx> <int_value>");

    // execute output-init functions
    let mut thunks: Vec<Value> = (0..output_labels.len())
        .map(|i| {
            let init_name = format!("#output_init_{i}");
            let fn_ref = *fn_map
                .get(&init_name)
                .unwrap_or_else(|| panic!("missing {init_name}"));
            let init_val = match fn_ref {
                FunRef::Bytecode(idx) => vm.execute(idx, vec![]),
                FunRef::Wasm(_) => panic!("{init_name} compiled to WASM incorrectly"),
            };
            let (initial_head, next_thunk) = VM::<WasmtimeBackend>::unpack_initial_output(init_val);
            if let Some(head) = initial_head {
                println!("[{i}] {}: {head}", output_labels[i]);
            }
            next_thunk
        })
        .collect();

    let stdin = std::io::stdin();
    for line in stdin.lock().lines() {
        let line = line.expect("stdin read error");
        let line = line.trim();
        if line.is_empty() {
            continue;
        }
        let mut parts = line.split_ascii_whitespace();
        let (Some(idx_tok), Some(val_tok), None) = (parts.next(), parts.next(), parts.next())
        else {
            eprintln!("expected '<channel_idx> <value>', got {line:?}");
            continue;
        };
        let (Ok(channel_idx), Ok(val)) = (idx_tok.parse::<usize>(), val_tok.parse::<i32>()) else {
            eprintln!("could not parse '{idx_tok} {val_tok}'");
            continue;
        };
        if channel_idx >= vm.channels.len() {
            eprintln!("channel {channel_idx}/{} out of range", vm.channels.len());
            continue;
        }

        let updates = vm.step(&mut thunks, channel_idx, val);
        for (i, out_val) in updates {
            println!("[{i}] {}: {out_val}", output_labels[i as usize]);
        }
    }
}

fn pure_run(
    vm: &mut VM<WasmtimeBackend>,
    fn_map: &HashMap<String, FunRef>,
    main_param_types: &[Type],
    raw_args: &[String],
) {
    let mut runtime_args: Vec<i32> = raw_args
        .iter()
        .map(|s| {
            s.parse().unwrap_or_else(|_| {
                eprintln!("error: expected integer argument, got `{s}`");
                std::process::exit(2);
            })
        })
        .collect();

    if runtime_args.is_empty() && main_param_types == [Type::TUnit] {
        runtime_args.push(0);
    }

    if runtime_args.len() != main_param_types.len() {
        eprintln!(
            "error: `main` expects {} argument(s) {:?}, got {}",
            main_param_types.len(),
            main_param_types,
            runtime_args.len()
        );
        std::process::exit(2);
    }

    let fn_ref = *fn_map.get("main").expect("no 'main' function");

    let final_val = match fn_ref {
        FunRef::Wasm(idx) => Value::I32(vm.call_wasm(idx, &runtime_args)),
        FunRef::Bytecode(idx) => {
            let args: Vec<Value> = runtime_args
                .iter()
                .zip(main_param_types.iter())
                .map(|(&v, ty)| match ty {
                    Type::TUnit => Value::Unit,
                    Type::TBool => Value::Bool(v != 0),
                    _ => Value::I32(v),
                })
                .collect();
            vm.execute(idx, args)
        }
    };

    let forced = vm.force_all(final_val);
    println!("Result: {forced:?}");
}
