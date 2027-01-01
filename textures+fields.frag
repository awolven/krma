#version 450
#extension GL_ARB_separate_shader_objects : enable
#extension GL_EXT_buffer_reference2 : require
#extension GL_EXT_shader_explicit_arithmetic_types_int64 : require

layout(buffer_reference, std430, buffer_reference_align = 32) buffer _bucket {
  uint val[8]; // gpu minimum cache line size, slots 0 through 6 (if non-zero) are items in hash set, slot 7 (if non-zero) is link to next bucket
}; // for hashset logic

layout(buffer_reference, std430, buffer_reference_align = 4) buffer _table {
  uint val;
}; // for hashset logic

layout(buffer_reference, std430, buffer_reference_align = 4) buffer _counter {
  uint val;
}; // for hashset logic

layout(buffer_reference, std430, buffer_reference_align = 4)
readonly buffer FieldCoefficients {
    float values[];
};

#define max_depth 3 // for hashset logic

#define SELECT_BOX_DEPTH_2D 1024
#define SELECT_BOX_DEPTH_3D 4096
#define MAX_LIGHTS 10

struct light { // not used
  vec4 position;
  vec4 spotDirection;
  uint diffuse;
  uint specular;
  float constantAttenuation, linearAttenuation, quadraticAttenuation;
  float spotCutoff, spotExponent, padding;
};

layout(set = 0, binding = 1) uniform uniformBuffer { // partially used
  light lights[MAX_LIGHTS];
  uint num_lights;
  uint scene_ambient;
  float pointer_pos_x;
  float pointer_pos_y;
  uint64_t table;
  uint table_capacity;
} ub;

layout(set = 1, binding = 0) buffer select_buffer_2d {
  uint selected_objects_2d[][SELECT_BOX_DEPTH_2D];
} ;

layout(set = 1, binding = 1) buffer select_buffer_3d {
  uint selected_objects_3d[][SELECT_BOX_DEPTH_3D];
} ;

layout(set = 2, binding = 0) uniform sampler2D texSampler;

layout(push_constant) uniform pushConstant {
    layout(offset = 88)  float pxRange;
    layout(offset = 92)  uint polynomialOrder;
    layout(offset = 96)  uint64_t fieldAddress;
    layout(offset = 104) float fieldMin;
    layout(offset = 108) float fieldMax;
    layout(offset = 112) vec4 selectBox;
} pc;

layout(location = 0) flat in uint inObjectId;
layout(location = 1) in vec4 fragColor;
layout(location = 2) in vec2 fragTexCoord;
layout(location = 3) flat in uint primType;

layout(location = 6) flat in uint is2d;
layout(location = 9) in vec4 extents;

layout(location = 0) out vec4 outColor;

float median(float r, float g, float b){
  return max(min(r, g), min(max(r, g), b));
}

vec2 safeNormalize(in vec2 v){
  float len = length(v);
  len = (len > 0.0)? 1.0 / len : 0.0;
  return v * len;
}

uint hash(uint x) {
  x ^= x >> 16;
  x *= 0x7feb352dU;
  x ^= x >> 15;
  x *= 0x846ca68bU;
  x ^= x >> 16;
  return x;
} // for hashset logic

bool sethash (uint value) {
  if ( value == 0 ) return true;
  
  uint slot = hash(value) % (ub.table_capacity - 1);

  uint count = 0;
  
  while ( count < 50 )
    {
      uint prev = atomicCompSwap(_table(ub.table + uint64_t(slot) * 4).val, 0, value);
      if ( prev == 0 || prev == value ) {
	return true;
      }
      count += 1;

      slot = (slot + 1) % (ub.table_capacity - 1);
    }
  return false;
}

float evaluateField(vec2 uv, uint coefficientOffset)
{
    FieldCoefficients coefficients =
        FieldCoefficients(pc.fieldAddress);

    int order = int(pc.polynomialOrder);

    uint index = coefficientOffset
               + uint((order + 1) * (order + 2) / 2);

    float result = 0.0;

    for (int i = order; i >= 0; --i) {
        float row = 0.0;

        for (int j = order - i; j >= 0; --j) {
            row = fma(row, uv.y,
                      coefficients.values[--index]);
        }

        result = fma(result, uv.x, row);
    }

    return result;
}

vec4 fieldTexel(vec2 uv, uint coefficientOffset)
{
    float value = evaluateField(uv, coefficientOffset);

    float range = pc.fieldMax - pc.fieldMin;

    float t = range > 0.0
        ? clamp((value - pc.fieldMin) / range, 0.0, 1.0)
        : 0.5;

    float halfTexel = 0.5 / float(textureSize(texSampler, 0).x);

    return textureLod(texSampler,
		      vec2(mix(halfTexel, 1.0 - halfTexel, t), 0.5),
		      0.0);
    
    //return textureLod(texSampler, vec2(t, 0.5), 0.0);
}

void main () {

  switch (primType) {
    
  case 2:
    outColor = fragColor *
      texture(texSampler, fragTexCoord);
    break;
    
  case 3: {
    vec4 thesample = texture(texSampler, fragTexCoord);
    
    float sigDist =
      median(thesample.r,
	     thesample.g,
	     thesample.b) - 0.5;
    
    ivec2 sz = textureSize(texSampler, 0);
    
    float dx = dFdx(fragTexCoord.x) * sz.x;
    float dy = dFdy(fragTexCoord.y) * sz.y;
    
    float toPixels =
      pc.pxRange * inversesqrt(dx * dx + dy * dy);
    
    float opacity =
      clamp(sigDist * toPixels + 0.5, 0.0, 1.0);
    
    outColor =
      vec4(fragColor.rgb, fragColor.a * opacity);
    
    break;
  }
  case 4:
    {
      uint order = uint(pc.polynomialOrder);
      uint stride = (order + 1u) * (order + 2u) / 2u;
      uint offset = uint(gl_PrimitiveID) * stride;
      
      outColor = fragColor * fieldTexel(fragTexCoord, offset);
      break;
    }
  default:
    outColor = fragColor;
    break;
  }


  if (min(pc.selectBox.x, pc.selectBox.z) <= gl_FragCoord.x &&
      min(pc.selectBox.y, pc.selectBox.w) <= gl_FragCoord.y &&
      gl_FragCoord.x <= max(pc.selectBox.x, pc.selectBox.z) &&
      gl_FragCoord.y <= max(pc.selectBox.y, pc.selectBox.w)) {
    
    sethash(inObjectId);
  }

  if ((ub.pointer_pos_x - 0.5) <= gl_FragCoord.x &&
      (ub.pointer_pos_y - 0.5) <= gl_FragCoord.y &&
      gl_FragCoord.x < (ub.pointer_pos_x + 0.5) &&
      gl_FragCoord.y < (ub.pointer_pos_y + 0.5)) {
    
    if ( is2d == 1) {
      uint zIndex = uint(round((1.0 - gl_FragCoord.z) * SELECT_BOX_DEPTH_2D) + 0.5);
      uint row_size = 1;
      uint offset = uint(gl_FragCoord.y - ub.pointer_pos_y) * row_size
	+ uint(gl_FragCoord.x - ub.pointer_pos_x);
      if (selected_objects_2d[offset][zIndex] == 0) {
	selected_objects_2d[offset][zIndex] = inObjectId;
      } else { selected_objects_2d[offset][zIndex+1] = inObjectId; }
      
    } else {
      float near = extents.z;
      float far = extents.w;	
      float z = ((((near * far)/(far - (gl_FragCoord.z * (far - near)))) - near) / (far - near));
      float slotPos = pow(z, 0.25);
      uint slot = min(uint(slotPos * float(SELECT_BOX_DEPTH_3D)), SELECT_BOX_DEPTH_3D - 1u);
      uint row_size = uint(pc.selectBox.z) - uint(pc.selectBox.x);
      uint offset = uint(gl_FragCoord.y - pc.selectBox.y) * row_size
	+ uint(gl_FragCoord.x - pc.selectBox.x);
      if (selected_objects_3d[offset][slot] == 0) {
	selected_objects_3d[offset][slot] = inObjectId;
      }
    }
  }
}

