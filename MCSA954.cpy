       01  MCSA954I.                                                            
           02  FILLER PIC X(12).                                                
           02  MAPNAMEL    COMP  PIC  S9(4).                                    
           02  MAPNAMEF    PICTURE X.                                           
           02  FILLER REDEFINES MAPNAMEF.                                       
             03 MAPNAMEA    PICTURE X.                                          
           02  MAPNAMEI  PIC X(7).                                              
           02  PGMEL    COMP  PIC  S9(4).                                       
           02  PGMEF    PICTURE X.                                              
           02  FILLER REDEFINES PGMEF.                                          
             03 PGMEA    PICTURE X.                                             
           02  PGMEI  PIC X(8).                                                 
           02  TRANSIDL    COMP  PIC  S9(4).                                    
           02  TRANSIDF    PICTURE X.                                           
           02  FILLER REDEFINES TRANSIDF.                                       
             03 TRANSIDA    PICTURE X.                                          
           02  TRANSIDI  PIC X(4).                                              
           02  SYSDATEL    COMP  PIC  S9(4).                                    
           02  SYSDATEF    PICTURE X.                                           
           02  FILLER REDEFINES SYSDATEF.                                       
             03 SYSDATEA    PICTURE X.                                          
           02  SYSDATEI  PIC X(10).                                             
           02  SYSTIMEL    COMP  PIC  S9(4).                                    
           02  SYSTIMEF    PICTURE X.                                           
           02  FILLER REDEFINES SYSTIMEF.                                       
             03 SYSTIMEA    PICTURE X.                                          
           02  SYSTIMEI  PIC X(11).                                             
           02  TIPDOCL    COMP  PIC  S9(4).                                     
           02  TIPDOCF    PICTURE X.                                            
           02  FILLER REDEFINES TIPDOCF.                                        
             03 TIPDOCA    PICTURE X.                                           
           02  TIPDOCI  PIC X(02).                                              
           02  NRODOCL    COMP  PIC  S9(4).                                     
           02  NRODOCF    PICTURE X.                                            
           02  FILLER REDEFINES NRODOCF.                                        
             03 NRODOCA    PICTURE X.                                           
           02  NRODOCI  PIC 9(11).                                              
           02  NROBOXL    COMP  PIC  S9(4).                                     
           02  NROBOXF    PICTURE X.                                            
           02  FILLER REDEFINES NROBOXF.                                        
             03 NROBOXA    PICTURE X.                                           
           02  NROBOXI  PIC X(17).                                              
           02  NUMBOXL    COMP  PIC  S9(4).                                     
           02  NUMBOXF    PICTURE X.                                            
           02  FILLER REDEFINES NUMBOXF.                                        
             03 NUMBOXA    PICTURE X.                                           
           02  NUMBOXI  PIC 9(03).                                              
           02  NROCTAL    COMP  PIC  S9(4).                                     
           02  NROCTAF    PICTURE X.                                            
           02  FILLER REDEFINES NROCTAF.                                        
             03 NROCTAA    PICTURE X.                                           
           02  NROCTAI  PIC X(17).                                              
           02  NUMCTAL    COMP  PIC  S9(4).                                     
           02  NUMCTAF    PICTURE X.                                            
           02  FILLER REDEFINES NUMCTAF.                                        
             03 NUMCTAA    PICTURE X.                                           
           02  NUMCTAI  PIC 9(05).                                              
           02  TDOCAUL    COMP  PIC  S9(4).                                     
           02  TDOCAUF    PICTURE X.                                            
           02  FILLER REDEFINES TDOCAUF.                                        
             03 TDOCAUA    PICTURE X.                                           
           02  TDOCAUI  PIC X(17).                                              
           02  TDOCAUTL    COMP  PIC  S9(4).                                    
           02  TDOCAUTF    PICTURE X.                                           
           02  FILLER REDEFINES TDOCAUTF.                                       
             03 TDOCAUTA    PICTURE X.                                          
           02  TDOCAUTI  PIC X(02).                                             
           02  NDOCAUL    COMP  PIC  S9(4).                                     
           02  NDOCAUF    PICTURE X.                                            
           02  FILLER REDEFINES NDOCAUF.                                        
             03 NDOCAUA    PICTURE X.                                           
           02  NDOCAUI  PIC X(17).                                              
           02  NDOCAUTL    COMP  PIC  S9(4).                                    
           02  NDOCAUTF    PICTURE X.                                           
           02  FILLER REDEFINES NDOCAUTF.                                       
             03 NDOCAUTA    PICTURE X.                                          
           02  NDOCAUTI  PIC 9(11).                                             
           02  PORCOML    COMP  PIC  S9(4).                                     
           02  PORCOMF    PICTURE X.                                            
           02  FILLER REDEFINES PORCOMF.                                        
             03 PORCOMA    PICTURE X.                                           
           02  PORCOMI  PIC X(17).                                              
           02  PORCOMIL    COMP  PIC  S9(4).                                    
           02  PORCOMIF    PICTURE X.                                           
           02  FILLER REDEFINES PORCOMIF.                                       
             03 PORCOMIA    PICTURE X.                                          
           02  PORCOMII  PIC 9(03).                                             
           02  DIAL    COMP  PIC  S9(4).                                        
           02  DIAF    PICTURE X.                                               
           02  FILLER REDEFINES DIAF.                                           
             03 DIAA    PICTURE X.                                              
           02  DIAI  PIC X(17).                                                 
           02  DAYL    COMP  PIC  S9(4).                                        
           02  DAYF    PICTURE X.                                               
           02  FILLER REDEFINES DAYF.                                           
             03 DAYA    PICTURE X.                                              
           02  DAYI  PIC 9(02).                                                 
           02  MESL    COMP  PIC  S9(4).                                        
           02  MESF    PICTURE X.                                               
           02  FILLER REDEFINES MESF.                                           
             03 MESA    PICTURE X.                                              
           02  MESI  PIC X(1).                                                  
           02  MONTHL    COMP  PIC  S9(4).                                      
           02  MONTHF    PICTURE X.                                             
           02  FILLER REDEFINES MONTHF.                                         
             03 MONTHA    PICTURE X.                                            
           02  MONTHI  PIC 9(02).                                               
           02  ANIOL    COMP  PIC  S9(4).                                       
           02  ANIOF    PICTURE X.                                              
           02  FILLER REDEFINES ANIOF.                                          
             03 ANIOA    PICTURE X.                                             
           02  ANIOI  PIC X(1).                                                 
           02  YEARL    COMP  PIC  S9(4).                                       
           02  YEARF    PICTURE X.                                              
           02  FILLER REDEFINES YEARF.                                          
             03 YEARA    PICTURE X.                                             
           02  YEARI  PIC 9(04).                                                
           02  TDOCNAL    COMP  PIC  S9(4).                                     
           02  TDOCNAF    PICTURE X.                                            
           02  FILLER REDEFINES TDOCNAF.                                        
             03 TDOCNAA    PICTURE X.                                           
           02  TDOCNAI  PIC X(17).                                              
           02  TDONAUL    COMP  PIC  S9(4).                                     
           02  TDONAUF    PICTURE X.                                            
           02  FILLER REDEFINES TDONAUF.                                        
             03 TDONAUA    PICTURE X.                                           
           02  TDONAUI  PIC X(02).                                              
           02  NDOCNAL    COMP  PIC  S9(4).                                     
           02  NDOCNAF    PICTURE X.                                            
           02  FILLER REDEFINES NDOCNAF.                                        
             03 NDOCNAA    PICTURE X.                                           
           02  NDOCNAI  PIC X(17).                                              
           02  NDONAUL    COMP  PIC  S9(4).                                     
           02  NDONAUF    PICTURE X.                                            
           02  FILLER REDEFINES NDONAUF.                                        
             03 NDONAUA    PICTURE X.                                           
           02  NDONAUI  PIC 9(11).                                              
           02  MSSGL    COMP  PIC  S9(4).                                       
           02  MSSGF    PICTURE X.                                              
           02  FILLER REDEFINES MSSGF.                                          
             03 MSSGA    PICTURE X.                                             
           02  MSSGI  PIC X(72).                                                
           02  TECPF5L    COMP  PIC  S9(4).                                     
           02  TECPF5F    PICTURE X.                                            
           02  FILLER REDEFINES TECPF5F.                                        
             03 TECPF5A    PICTURE X.                                           
           02  TECPF5I  PIC X(13).                                              
       01  MCSA954O REDEFINES MCSA954I.                                         
           02  FILLER PIC X(12).                                                
           02  FILLER PICTURE X(3).                                             
           02  MAPNAMEO  PIC X(7).                                              
           02  FILLER PICTURE X(3).                                             
           02  PGMEO  PIC X(8).                                                 
           02  FILLER PICTURE X(3).                                             
           02  TRANSIDO  PIC X(4).                                              
           02  FILLER PICTURE X(3).                                             
           02  SYSDATEO  PIC X(10).                                             
           02  FILLER PICTURE X(3).                                             
           02  SYSTIMEO  PIC X(11).                                             
           02  FILLER PICTURE X(3).                                             
           02  TIPDOCO  PIC X(2).                                               
           02  FILLER PICTURE X(3).                                             
           02  NRODOCO PIC 9(11).                                               
           02  FILLER PICTURE X(3).                                             
           02  NROBOXO  PIC X(17).                                              
           02  FILLER PICTURE X(3).                                             
           02  NUMBOXO PIC 9(03).                                               
           02  FILLER PICTURE X(3).                                             
           02  NROCTAO  PIC X(17).                                              
           02  FILLER PICTURE X(3).                                             
           02  NUMCTAO PIC 9(05).                                               
           02  FILLER PICTURE X(3).                                             
           02  TDOCAUO  PIC X(17).                                              
           02  FILLER PICTURE X(3).                                             
           02  TDOCAUTO  PIC X(2).                                              
           02  FILLER PICTURE X(3).                                             
           02  NDOCAUO  PIC X(17).                                              
           02  FILLER PICTURE X(3).                                             
           02  NDOCAUTO PIC 9(11).                                              
           02  FILLER PICTURE X(3).                                             
           02  PORCOMO  PIC X(17).                                              
           02  FILLER PICTURE X(3).                                             
           02  PORCOMIO PIC 9(03).                                              
           02  FILLER PICTURE X(3).                                             
           02  DIAO  PIC X(17).                                                 
           02  FILLER PICTURE X(3).                                             
           02  DAYO PIC 9(02).                                                  
           02  FILLER PICTURE X(3).                                             
           02  MESO  PIC X(1).                                                  
           02  FILLER PICTURE X(3).                                             
           02  MONTHO PIC 9(02).                                                
           02  FILLER PICTURE X(3).                                             
           02  ANIOO  PIC X(1).                                                 
           02  FILLER PICTURE X(3).                                             
           02  YEARO PIC 9(04).                                                 
           02  FILLER PICTURE X(3).                                             
           02  TDOCNAO  PIC X(17).                                              
           02  FILLER PICTURE X(3).                                             
           02  TDONAUO PIC X(02).                                               
           02  FILLER PICTURE X(3).                                             
           02  NDOCNAO  PIC X(17).                                              
           02  FILLER PICTURE X(3).                                             
           02  NDONAUO PIC 9(11).                                               
           02  FILLER PICTURE X(3).                                             
           02  MSSGO PIC X(72).                                                 
           02  FILLER PICTURE X(3).                                             
           02  TECPF5O  PIC X(13).                                              
       01  MCSB954I.                                                            
           02  FILLER PIC X(12).                                                
           02  MAPNAM2L    COMP  PIC  S9(4).                                    
           02  MAPNAM2F    PICTURE X.                                           
           02  FILLER REDEFINES MAPNAM2F.                                       
             03 MAPNAM2A    PICTURE X.                                          
           02  MAPNAM2I  PIC X(7).                                              
           02  PGM2L    COMP  PIC  S9(4).                                       
           02  PGM2F    PICTURE X.                                              
           02  FILLER REDEFINES PGM2F.                                          
             03 PGM2A    PICTURE X.                                             
           02  PGM2I  PIC X(8).                                                 
           02  TRANSI2L    COMP  PIC  S9(4).                                    
           02  TRANSI2F    PICTURE X.                                           
           02  FILLER REDEFINES TRANSI2F.                                       
             03 TRANSI2A    PICTURE X.                                          
           02  TRANSI2I  PIC X(4).                                              
           02  SYSDAT2L    COMP  PIC  S9(4).                                    
           02  SYSDAT2F    PICTURE X.                                           
           02  FILLER REDEFINES SYSDAT2F.                                       
             03 SYSDAT2A    PICTURE X.                                          
           02  SYSDAT2I  PIC X(10).                                             
           02  SYSTIM2L    COMP  PIC  S9(4).                                    
           02  SYSTIM2F    PICTURE X.                                           
           02  FILLER REDEFINES SYSTIM2F.                                       
             03 SYSTIM2A    PICTURE X.                                          
           02  SYSTIM2I  PIC X(11).                                             
           02  TIPDOC2L    COMP  PIC  S9(4).                                    
           02  TIPDOC2F    PICTURE X.                                           
           02  FILLER REDEFINES TIPDOC2F.                                       
             03 TIPDOC2A    PICTURE X.                                          
           02  TIPDOC2I  PIC X(02).                                             
           02  NRODOC2L    COMP  PIC  S9(4).                                    
           02  NRODOC2F    PICTURE X.                                           
           02  FILLER REDEFINES NRODOC2F.                                       
             03 NRODOC2A    PICTURE X.                                          
           02  NRODOC2I  PIC 9(11).                                             
           02  NROBOX2L    COMP  PIC  S9(4).                                    
           02  NROBOX2F    PICTURE X.                                           
           02  FILLER REDEFINES NROBOX2F.                                       
             03 NROBOX2A    PICTURE X.                                          
           02  NROBOX2I  PIC X(17).                                             
           02  NUMBOX2L    COMP  PIC  S9(4).                                    
           02  NUMBOX2F    PICTURE X.                                           
           02  FILLER REDEFINES NUMBOX2F.                                       
             03 NUMBOX2A    PICTURE X.                                          
           02  NUMBOX2I  PIC 9(03).                                             
           02  NROCTA2L    COMP  PIC  S9(4).                                    
           02  NROCTA2F    PICTURE X.                                           
           02  FILLER REDEFINES NROCTA2F.                                       
             03 NROCTA2A    PICTURE X.                                          
           02  NROCTA2I  PIC X(17).                                             
           02  NUMCTA2L    COMP  PIC  S9(4).                                    
           02  NUMCTA2F    PICTURE X.                                           
           02  FILLER REDEFINES NUMCTA2F.                                       
             03 NUMCTA2A    PICTURE X.                                          
           02  NUMCTA2I  PIC 9(05).                                             
           02  TDOCAU2L    COMP  PIC  S9(4).                                    
           02  TDOCAU2F    PICTURE X.                                           
           02  FILLER REDEFINES TDOCAU2F.                                       
             03 TDOCAU2A    PICTURE X.                                          
           02  TDOCAU2I  PIC X(17).                                             
           02  TDOCAU3L    COMP  PIC  S9(4).                                    
           02  TDOCAU3F    PICTURE X.                                           
           02  FILLER REDEFINES TDOCAU3F.                                       
             03 TDOCAU3A    PICTURE X.                                          
           02  TDOCAU3I  PIC X(02).                                             
           02  NDOCAU2L    COMP  PIC  S9(4).                                    
           02  NDOCAU2F    PICTURE X.                                           
           02  FILLER REDEFINES NDOCAU2F.                                       
             03 NDOCAU2A    PICTURE X.                                          
           02  NDOCAU2I  PIC X(17).                                             
           02  NDOCAU3L    COMP  PIC  S9(4).                                    
           02  NDOCAU3F    PICTURE X.                                           
           02  FILLER REDEFINES NDOCAU3F.                                       
             03 NDOCAU3A    PICTURE X.                                          
           02  NDOCAU3I  PIC 9(11).                                             
           02  PORCOM2L    COMP  PIC  S9(4).                                    
           02  PORCOM2F    PICTURE X.                                           
           02  FILLER REDEFINES PORCOM2F.                                       
             03 PORCOM2A    PICTURE X.                                          
           02  PORCOM2I  PIC X(17).                                             
           02  PORCOM3L    COMP  PIC  S9(4).                                    
           02  PORCOM3F    PICTURE X.                                           
           02  FILLER REDEFINES PORCOM3F.                                       
             03 PORCOM3A    PICTURE X.                                          
           02  PORCOM3I  PIC 9(03).                                             
           02  DIA2L    COMP  PIC  S9(4).                                       
           02  DIA2F    PICTURE X.                                              
           02  FILLER REDEFINES DIA2F.                                          
             03 DIA2A    PICTURE X.                                             
           02  DIA2I  PIC X(17).                                                
           02  DAY2L    COMP  PIC  S9(4).                                       
           02  DAY2F    PICTURE X.                                              
           02  FILLER REDEFINES DAY2F.                                          
             03 DAY2A    PICTURE X.                                             
           02  DAY2I  PIC 9(02).                                                
           02  MES2L    COMP  PIC  S9(4).                                       
           02  MES2F    PICTURE X.                                              
           02  FILLER REDEFINES MES2F.                                          
             03 MES2A    PICTURE X.                                             
           02  MES2I  PIC X(1).                                                 
           02  MONTH2L    COMP  PIC  S9(4).                                     
           02  MONTH2F    PICTURE X.                                            
           02  FILLER REDEFINES MONTH2F.                                        
             03 MONTH2A    PICTURE X.                                           
           02  MONTH2I  PIC 9(02).                                              
           02  ANIO2L    COMP  PIC  S9(4).                                      
           02  ANIO2F    PICTURE X.                                             
           02  FILLER REDEFINES ANIO2F.                                         
             03 ANIO2A    PICTURE X.                                            
           02  ANIO2I  PIC X(1).                                                
           02  YEAR2L    COMP  PIC  S9(4).                                      
           02  YEAR2F    PICTURE X.                                             
           02  FILLER REDEFINES YEAR2F.                                         
             03 YEAR2A    PICTURE X.                                            
           02  YEAR2I  PIC 9(04).                                               
           02  NUECUEL    COMP  PIC  S9(4).                                     
           02  NUECUEF    PICTURE X.                                            
           02  FILLER REDEFINES NUECUEF.                                        
             03 NUECUEA    PICTURE X.                                           
           02  NUECUEI  PIC X(20).                                              
           02  NUECTAL    COMP  PIC  S9(4).                                     
           02  NUECTAF    PICTURE X.                                            
           02  FILLER REDEFINES NUECTAF.                                        
             03 NUECTAA    PICTURE X.                                           
           02  NUECTAI  PIC 9(05).                                              
           02  MSSG2L    COMP  PIC  S9(4).                                      
           02  MSSG2F    PICTURE X.                                             
           02  FILLER REDEFINES MSSG2F.                                         
             03 MSSG2A    PICTURE X.                                            
           02  MSSG2I  PIC X(72).                                               
           02  TECPF5BL    COMP  PIC  S9(4).                                    
           02  TECPF5BF    PICTURE X.                                           
           02  FILLER REDEFINES TECPF5BF.                                       
             03 TECPF5BA    PICTURE X.                                          
           02  TECPF5BI  PIC X(13).                                             
       01  MCSB954O REDEFINES MCSB954I.                                         
           02  FILLER PIC X(12).                                                
           02  FILLER PICTURE X(3).                                             
           02  MAPNAM2O  PIC X(7).                                              
           02  FILLER PICTURE X(3).                                             
           02  PGM2O  PIC X(8).                                                 
           02  FILLER PICTURE X(3).                                             
           02  TRANSI2O  PIC X(4).                                              
           02  FILLER PICTURE X(3).                                             
           02  SYSDAT2O  PIC X(10).                                             
           02  FILLER PICTURE X(3).                                             
           02  SYSTIM2O  PIC X(11).                                             
           02  FILLER PICTURE X(3).                                             
           02  TIPDOC2O  PIC X(2).                                              
           02  FILLER PICTURE X(3).                                             
           02  NRODOC2O PIC 9(11).                                              
           02  FILLER PICTURE X(3).                                             
           02  NROBOX2O  PIC X(17).                                             
           02  FILLER PICTURE X(3).                                             
           02  NUMBOX2O PIC 9(03).                                              
           02  FILLER PICTURE X(3).                                             
           02  NROCTA2O  PIC X(17).                                             
           02  FILLER PICTURE X(3).                                             
           02  NUMCTA2O PIC 9(05).                                              
           02  FILLER PICTURE X(3).                                             
           02  TDOCAU2O  PIC X(17).                                             
           02  FILLER PICTURE X(3).                                             
           02  TDOCAU3O  PIC X(2).                                              
           02  FILLER PICTURE X(3).                                             
           02  NDOCAU2O  PIC X(17).                                             
           02  FILLER PICTURE X(3).                                             
           02  NDOCAU3O PIC 9(11).                                              
           02  FILLER PICTURE X(3).                                             
           02  PORCOM2O  PIC X(17).                                             
           02  FILLER PICTURE X(3).                                             
           02  PORCOM3O PIC 9(03).                                              
           02  FILLER PICTURE X(3).                                             
           02  DIA2O  PIC X(17).                                                
           02  FILLER PICTURE X(3).                                             
           02  DAY2O PIC 9(02).                                                 
           02  FILLER PICTURE X(3).                                             
           02  MES2O  PIC X(1).                                                 
           02  FILLER PICTURE X(3).                                             
           02  MONTH2O PIC 9(02).                                               
           02  FILLER PICTURE X(3).                                             
           02  ANIO2O  PIC X(1).                                                
           02  FILLER PICTURE X(3).                                             
           02  YEAR2O PIC 9(04).                                                
           02  FILLER PICTURE X(3).                                             
           02  NUECUEO  PIC X(20).                                              
           02  FILLER PICTURE X(3).                                             
           02  NUECTAO PIC 9(05).                                               
           02  FILLER PICTURE X(3).                                             
           02  MSSG2O PIC X(72).                                                
           02  FILLER PICTURE X(3).                                             
           02  TECPF5BO  PIC X(13).                                             

