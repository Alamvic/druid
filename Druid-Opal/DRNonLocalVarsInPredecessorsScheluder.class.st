"
Spills values produced in one basic block and used in another into temporary variables. This keeps incidental SSA values off the stack passed between basic blocks during treegraph bytecode generation.
"
Class {
	#name : 'DRNonLocalVarsInPredecessorsScheluder',
	#superclass : 'DROptimisation',
	#category : 'Druid-Opal-Optimizations',
	#package : 'Druid-Opal',
	#tag : 'Optimizations'
}

{ #category : 'operations' }
DRNonLocalVarsInPredecessorsScheluder >> applyTo: aDRControlFlowGraph [

	self spillNonLocalVarsInPredecessors: aDRControlFlowGraph
]

{ #category : 'instance creation' }
DRNonLocalVarsInPredecessorsScheluder >> newUniqueTempName [

	^ UUID new asString
]

{ #category : 'private' }
DRNonLocalVarsInPredecessorsScheluder >> shouldSpill: instruction [

	"DRInitializeScope produces no stack value.
	DRBCLoadReceiver can push the receiver again where it is used"
	
	instruction class = DRInitializeScope ifTrue: [ ^ false ].
	instruction isLoadReceiver ifTrue: [ ^ false ].
	
	^ true
]

{ #category : 'private' }
DRNonLocalVarsInPredecessorsScheluder >> spillDependency: dep usedIn: bb cfg: cfg [

	| tempName store load localUsers |
	"Only values produced in this CFG can be stored next to their definition.
	 Dependencies from an enclosing CFG are closure-copied values."
	(cfg blocks includes: dep basicBlock) ifFalse: [ ^ self ].
	(self shouldSpill: dep) ifFalse: [ ^ self ].

	localUsers := (dep users select: [ :u | u basicBlock = bb ]) sorted: [
		              :a
		              :b | a indexInBasicBlock < b indexInBasicBlock ].
	localUsers ifEmpty: [ ^ self ].

	tempName := self newUniqueTempName.
	cfg addTempNameToScope: tempName.
	store := DRBCStoreTemporaryVariable
		         operands: {
				         tempName.
				         dep value }
		         result: DRNoRegister new.
	cfg addScopeToInstructionIfNeeded: store.
	dep addNext: store.

	load := DRBCLoadTemporaryVariable
		        operands: { tempName }
		        result: cfg instructionFactory allocateTemporaryRegister.
	cfg addScopeToInstructionIfNeeded: load.

	localUsers first addBefore: load.
	localUsers do: [ :localUser |
		localUser replaceDependency: dep by: load ]
]

{ #category : 'operations' }
DRNonLocalVarsInPredecessorsScheluder >> spillNonLocalVarsInPredecessors: cfg [

	cfg blocksInReversePostOrderDo: [ :bb | "For each dependency used in bb, store it next to its definition and load it before its uses"
			bb dependencies do: [ :dep |
				self spillDependency: dep usedIn: bb cfg: cfg ] ]
]
