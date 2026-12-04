import * as THREE from 'three';
import {OrbitControls} from 'three/addons/controls/OrbitControls.js';
const $=id=>document.getElementById(id);
async function start(){
 const response=await fetch('./terrain.json',{cache:'no-store'}); if(!response.ok) throw Error('terrain.json unavailable'); const d=await response.json();
 $('location').textContent=d.label; $('status').textContent=d.synthetic?'Synthetic demo — run the R script to replace with real data.':'Real terrain and OSM buildings • illustrative pluvial runoff' ;
 const {rows,cols,dx,dz,heights,reference}=d; if(d.model!=="pluvial-v2" || heights.length!==rows*cols) throw Error("Run 02_rainfall_flood_model.R first"); const W=cols*dx,L=rows*dz,extent=Math.max(W,L),ex=3;
 const sc=d.scenario; if(!sc || !Array.isArray(sc.times) || sc.times.length<2) throw Error('Missing precomputed scenario');
 const bytes=await fetch('./'+sc.frameFile,{cache:'no-store'}); if(!bytes.ok) throw Error('Missing flood_frames.bin');
 const buffer=await bytes.arrayBuffer(), cellCount=rows*cols;
 if(buffer.byteLength!==sc.times.length*cellCount*4) throw Error('Frame size mismatch: regenerate terrain.json and flood_frames.bin together');
 const frames=new Float32Array(buffer); const duration=sc.times[sc.times.length-1];
 $('rainOut').textContent=sc.rain_mm_h+' mm/h'; $('stageOut').textContent=Math.round(sc.runoff*100)+'%'; $('eventDuration').textContent=sc.hours+' h rainfall • '+sc.playbackSeconds+' s playback at 1×';
 const scene=new THREE.Scene();scene.background=new THREE.Color(0x182b3c);scene.fog=new THREE.Fog(0x182b3c,extent*2,extent*6);
 const camera=new THREE.PerspectiveCamera(48,1,1,extent*12);camera.position.set(extent*.85,extent*.72,extent*.95);
 const renderer=new THREE.WebGLRenderer({antialias:true});renderer.setPixelRatio(Math.min(devicePixelRatio,1.5));$('view').appendChild(renderer.domElement);
 const controls=new OrbitControls(camera,renderer.domElement);controls.enableDamping=true;controls.target.set(0,heights.reduce((a,b)=>a+b,0)/heights.length*ex,0);
 scene.add(new THREE.HemisphereLight(0xd5eaff,0x59674c,2));const sun=new THREE.DirectionalLight(0xffefd7,2);sun.position.set(-extent,extent,extent);scene.add(sun);
 const g=new THREE.PlaneGeometry((cols-1)*dx,(rows-1)*dz,cols-1,rows-1);g.rotateX(-Math.PI/2);const pos=g.attributes.position;const colors=[];const maxH=heights.reduce((a,b)=>Math.max(a,b),0);for(let i=0;i<heights.length;i++){pos.setY(i,heights[i]*ex);const c=new THREE.Color().setHSL(.29-heights[i]/Math.max(maxH,1)*.15,.26,.29+heights[i]/Math.max(maxH,1)*.25);colors.push(c.r,c.g,c.b);}g.setAttribute('color',new THREE.Float32BufferAttribute(colors,3));g.computeVertexNormals();scene.add(new THREE.Mesh(g,new THREE.MeshStandardMaterial({vertexColors:true,side:THREE.DoubleSide})));
 function terrainAt(x,z){const c=Math.max(0,Math.min(cols-1,Math.floor(x/dx+cols/2))),r=Math.max(0,Math.min(rows-1,Math.floor(z/dz+rows/2)));return heights[r*cols+c];}
 for(const line of d.waterways){if(line.length<2)continue;const pts=line.map(p=>new THREE.Vector3(p[0],terrainAt(p[0],p[1])*ex+1,p[1]));scene.add(new THREE.Line(new THREE.BufferGeometry().setFromPoints(pts),new THREE.LineBasicMaterial({color:0x53c7f1})));}
 const waterG=g.clone();const waterPos=waterG.attributes.position;waterPos.setUsage(THREE.DynamicDrawUsage);
 const wetDepth=new Float32Array(cellCount);waterG.setAttribute('wetDepth',new THREE.BufferAttribute(wetDepth,1).setUsage(THREE.DynamicDrawUsage));
 const waterMat=new THREE.ShaderMaterial({transparent:true,depthWrite:false,side:THREE.DoubleSide,uniforms:{time:{value:0}},vertexShader:'attribute float wetDepth; varying float dep; varying vec3 p; void main(){dep=wetDepth;p=position;gl_Position=projectionMatrix*modelViewMatrix*vec4(position,1.);}',fragmentShader:'uniform float time; varying float dep; varying vec3 p; void main(){if(dep<0.001)discard;float a=sin(p.x*.07+p.z*.035-time*2.)*.5+.5;float b=sin(p.z*.11-time*1.5)*.5+.5;vec3 col=mix(vec3(.05,.48,.85),vec3(.25,.8,1.),a*.35+b*.22);gl_FragColor=vec4(col,mix(.35,.85,smoothstep(.001,.10,dep)));}'});const water=new THREE.Mesh(waterG,waterMat);water.frustumCulled=false;scene.add(water);
 const bld=d.buildings;const boxes=new THREE.InstancedMesh(new THREE.BoxGeometry(1,1,1),new THREE.MeshStandardMaterial(),bld.length);const obj=new THREE.Object3D();bld.forEach((b,i)=>{obj.position.set(b.x,b.e*ex+b.height*ex/2,b.z);obj.scale.set(b.size,b.height*ex,b.size);obj.updateMatrix();boxes.setMatrixAt(i,obj.matrix);});scene.add(boxes);
 const N=1400,rainP=new Float32Array(N*6);const rainG=new THREE.BufferGeometry();rainG.setAttribute('position',new THREE.BufferAttribute(rainP,3).setUsage(THREE.DynamicDrawUsage));const rain=new THREE.LineSegments(rainG,new THREE.LineBasicMaterial({color:0xa5d8ff,transparent:true,opacity:.48}));rain.frustumCulled=false;scene.add(rain);
 const drops=Array.from({length:N},()=>[(Math.random()-.5)*W,Math.random()*extent*.45+maxH*ex,(Math.random()-.5)*L]);
 const dryColor=new THREE.Color(0xc9c9b9), wetColor=new THREE.Color(0xff654b);
 let running=false, elapsed=0, prev=performance.now(), lastIndex=-1, clock=0;
 function update(index){
   if(index===lastIndex)return;lastIndex=index;
   const depth=frames.subarray(index*cellCount,(index+1)*cellCount);
   for(let i=0;i<cellCount;i++){
     const v=depth[i];wetDepth[i]=v;
     waterPos.setY(i,(heights[i]+Math.min(v,sc.displayMax))*ex+.20);
   }
   waterPos.needsUpdate=true;waterG.attributes.wetDepth.needsUpdate=true;
   const amber=new THREE.Color(0xffc04d),color=new THREE.Color();
   bld.forEach((b,i)=>{const v=depth[b.cell];
     if(v>=.1)color.copy(wetColor);else color.copy(dryColor).lerp(amber,Math.min(1,v/.1));
     boxes.setColorAt(i,color);
   });
   if(boxes.instanceColor)boxes.instanceColor.needsUpdate=true;
   const m=sc.metrics[index];
   $('area').textContent=m.area_km2.toFixed(3)+' km²';$('count').textContent=m.exposed.toLocaleString()+' / '+bld.length.toLocaleString();
   $('depth').textContent=m.maxDepth.toFixed(2)+' m'+(m.maxDepth>sc.displayMax?' (3+ display)':'');
   $('over3').textContent=m.over3.toFixed(3)+' km²';
   $('elapsed').textContent=(sc.times[index]/60).toFixed(1)+' min';
 }
 function showTime(){let lo=0,hi=sc.times.length-1;while(lo<hi){const mid=Math.ceil((lo+hi)/2);if(sc.times[mid]<=elapsed)lo=mid;else hi=mid-1;}update(lo);$('seek').value=Math.round(elapsed/duration*1000);$('progress').textContent=Math.floor(elapsed/duration*100)+'%';}
 function pause(){running=false;$('play').textContent='▶ Play';}
 $('play').disabled=$('reset').disabled=$('seek').disabled=false;
 $('play').onclick=()=>{if(running){pause();return;}if(elapsed>=duration){elapsed=0;showTime();}running=true;$('play').textContent='Ⅱ Pause';};
 $('reset').onclick=()=>{pause();elapsed=clock=0;showTime();};
 $('seek').oninput=()=>{pause();elapsed=duration*(+$('seek').value)/1000;showTime();};
 function resize(){const v=$('view');renderer.setSize(v.clientWidth,v.clientHeight);camera.aspect=v.clientWidth/v.clientHeight;camera.updateProjectionMatrix();}new ResizeObserver(resize).observe($('view'));resize();showTime();
 function frame(now){const dt=Math.max(0,(now-prev)/1000);prev=now;const visualDt=Math.min(.05,dt),intensity=sc.rain_mm_h;
   if(running){elapsed=Math.min(duration,elapsed+Math.min(dt,.1)*duration/sc.playbackSeconds*(+$('speed').value));clock+=visualDt;showTime();
     for(let i=0;i<N;i++){const p=drops[i];p[1]-=visualDt*extent*.4;p[0]-=visualDt*extent*.035;if(p[1]<terrainAt(p[0],p[2])*ex||p[0]<-W/2){p[1]=maxH*ex+extent*.45;p[0]=(Math.random()-.5)*W;}const j=i*6;rainP[j]=p[0];rainP[j+1]=p[1];rainP[j+2]=p[2];rainP[j+3]=p[0]+extent*.003;rainP[j+4]=p[1]+extent*.017;rainP[j+5]=p[2];}
     rainG.attributes.position.needsUpdate=true;if(elapsed>=duration)pause();
   }
   waterMat.uniforms.time.value=clock;rainG.setDrawRange(0,Math.min(N,Math.floor(N*intensity/150))*2);rain.visible=$('showRain').checked&&running&&intensity>0;water.visible=$('showWater').checked;boxes.visible=$('showBuildings').checked;controls.update();renderer.render(scene,camera);requestAnimationFrame(frame);
 }requestAnimationFrame(frame);
}
start().catch(e=>{$('status').textContent='Could not start: '+e.message;console.error(e);});
