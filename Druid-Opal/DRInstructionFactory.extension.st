Extension { #name : 'DRInstructionFactory' }

{ #category : '*Druid-Opal' }
DRInstructionFactory >> initializePragma [
	
	^ DRInitializePragma pragmas.
]

{ #category : '*Druid-Opal' }
DRInstructionFactory >> initializeScope: aDRScope [

	^ DRInitializeScope scope: aDRScope
]

{ #category : '*Druid-Opal' }
DRInstructionFactory >> loadBytecodeReceiver [

	^ DRBCLoadReceiver result: self allocateTemporaryRegister
]

{ #category : '*Druid-Opal' }
DRInstructionFactory >> loadMethodArgument: index [

	| name |
	name := 'arg' , index asString.

	^ DRBCLoadArgument
		  operands: { index . name }
		  result: self allocateTemporaryRegister
]
