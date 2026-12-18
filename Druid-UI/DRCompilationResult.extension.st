Extension { #name : 'DRCompilationResult' }

{ #category : '*Druid-UI' }
DRCompilationResult >> inspectionFailures: aBuilder [

	                <inspectorPresentationOrder: 1 title: 'Failures'>
	                ^ aBuilder newTable
		                  items: self methodFailures;
		                  addColumn: (SpStringTableColumn
				                   title: 'Class'
				                   evaluated: [ :e | e at: #className ]);
		                  addColumn: (SpStringTableColumn
				                   title: 'Selector'
				                   evaluated: [ :e | e at: #selector ]);
		                  addColumn:
			                  (SpStringTableColumn
				                   title: 'Error'
				                   evaluated: [ :e | e at: #error ]);
		                  yourself
]

{ #category : '*Druid-UI' }
DRCompilationResult >> inspectionReport: aBuilder [

	                <inspectorPresentationOrder: 0 title: 'Report'>
	                ^ aBuilder newTable
		                  items: self classReports;
		                  addColumn: (SpStringTableColumn
				                   title: 'Class'
				                   evaluated: [ :e | e at: #className ]);
		                  addColumn: (SpStringTableColumn
				                   title: 'Methods'
				                   evaluated: [ :e | (e at: #total) asString ]);
		                  addColumn: (SpStringTableColumn
				                   title: 'Compiled'
				                   evaluated: [ :e | (e at: #compiled) asString ]);
		                  addColumn: (SpStringTableColumn
				                   title: 'Failed'
				                   evaluated: [ :e | (e at: #failed) asString ]);
		                  yourself
]
