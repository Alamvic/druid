Class {
	#name : 'DRExecutionStack',
	#superclass : 'Object',
	#instVars : [
		'stateStack',
		'mirrorStack'
	],
	#category : 'Druid-CompilerCompiler',
	#package : 'Druid',
	#tag : 'CompilerCompiler'
}

{ #category : 'merging' }
DRExecutionStack >> addTo: aDRExecutionStack [ 
	
	self assert: mirrorStack = aDRExecutionStack mirrorStack.
	
	stateStack withIndexDo: [ :e :i |
		e addTo: (aDRExecutionStack frameAt: i)
	]
]

{ #category : 'accessing' }
DRExecutionStack >> at: index [

	^ stateStack at: index
]

{ #category : 'accessing' }
DRExecutionStack >> baseFrame [
	
	^ stateStack last
]

{ #category : 'as yet unclassified' }
DRExecutionStack >> clearTemporaryInstructions [

	stateStack do: [ :stack | stack temporaries removeAll ]
]

{ #category : 'enumerating' }
DRExecutionStack >> detectFrame: aFullBlockClosure [ 
	
	^ stateStack detect: aFullBlockClosure ifNone: [ ^ nil ]
]

{ #category : 'accessing' }
DRExecutionStack >> frameAt: anInteger [ 
	
	^ stateStack at: anInteger
]

{ #category : 'accessing' }
DRExecutionStack >> frameAt: index ifAbsent: aBlock [

	^ stateStack at: index ifAbsent: aBlock
]

{ #category : 'accessing' }
DRExecutionStack >> framesDo: aBlock [
	
	^ stateStack do: aBlock
]

{ #category : 'testing' }
DRExecutionStack >> ifEmpty: aFullBlockClosure [

	stateStack ifEmpty: aFullBlockClosure
]

{ #category : 'accessing' }
DRExecutionStack >> indexOfFrame: aDRStackFrame [ 
	
	^ stateStack indexOf: aDRStackFrame
]

{ #category : 'initialization' }
DRExecutionStack >> initialize [

	super initialize.
	mirrorStack := Stack new.
	stateStack := Stack new
]

{ #category : 'accessing' }
DRExecutionStack >> mirrorStack [
	^ mirrorStack
]

{ #category : 'accessing' }
DRExecutionStack >> popFrame [
	
	mirrorStack pop.
	^ stateStack pop
]

{ #category : 'copying' }
DRExecutionStack >> postCopy [

	super postCopy.
	mirrorStack := mirrorStack copy.
	
	stateStack withIndexDo: [ :e :i |
		self haltIf: [(mirrorStack at: i) ~~ e mirrorFrame] ].
	stateStack := stateStack collect: [ :frame | frame copy ].
	stateStack withIndexDo: [ :e :i |
		self haltIf: [(mirrorStack at: i) ~~ e mirrorFrame] ]
	
]

{ #category : 'frames' }
DRExecutionStack >> pushFrame: aDRStackStack [

	mirrorStack push: aDRStackStack mirrorFrame.
	stateStack push: aDRStackStack
]

{ #category : 'frames' }
DRExecutionStack >> pushMergeFrame: aDRStackStack [

	mirrorStack push: aDRStackStack mirrorFrame.
	stateStack push: aDRStackStack
]

{ #category : 'as yet unclassified' }
DRExecutionStack >> replaceTemporaries: anInstruction by: anotherInstruction [

	stateStack
		select: [ :frame | frame temporaries includes: anInstruction ]
		thenDo: [ :frame | frame replaceTemporaries: anInstruction by: anotherInstruction ]
]

{ #category : 'accessing' }
DRExecutionStack >> size [

	^ stateStack size
]

{ #category : 'as yet unclassified' }
DRExecutionStack >> temporariesFromExecutionStack: aOCNode [
 
	| allTemporaries |
	allTemporaries := stateStack select: [ :frame | aOCNode allParents includes: frame method ] thenCollect: [ :frame | frame temporaries ].
	^ allTemporaries inject: Dictionary new	into: [ :total :temps | total , temps ]
]

{ #category : 'accessing' }
DRExecutionStack >> topFrame [
	
	^ stateStack top
]
