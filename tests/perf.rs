use prettyless::*;

#[test]
fn stress_append_left_assoc() {
    let arena = Arena::new();
    let mut doc = arena.nil();
    for _ in 0..100000 {
        doc = doc.append("a");
    }
    let _ = doc.print(80).to_string();
}

#[test]
fn stress_append_right_assoc() {
    let arena = Arena::new();
    let mut doc = arena.nil().into_doc();
    for _ in 0..100000 {
        doc = arena.text("a").append(doc).into_doc();
    }
    let _ = doc.print(80).to_string();
}
