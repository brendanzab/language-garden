; An example that demonstrates the limits of where the `void` type can appear in
; LLVM IR. This is important as we can't naively translate a “unit type” to the
; LLVM’s `void` type.

; %Foo = type { void }    ; error: void type only allowed for function results

define void @return-void() {
  ret void
}

; define void @return-void-param(i32 %x) {
;   ret void %x
; } ; error: expected '=' after instruction name

; define void @void-param(void %x) {
;   ;                     ^ error: void type only allowed for function results
;   ret void %x
; }

define i32 @main() {
  call void @return-void()
  ; %x = call void @return-void()   ; error: instructions returning void cannot have a name
  ret i32 0
}
